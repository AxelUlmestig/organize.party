-include .env
export

# --- Fogpipe Cloud deployment ---------------------------------------------
#
# ORG is the organization's opaque id — the one image paths are built from,
# not its readable name. It is read from your login when you belong to exactly
# one organization, so there is usually nothing to pass. TAG defaults to the
# current commit.
#
# Secrets (SMTP, and an off-platform backup target if you want one) go in
# infra/secrets.auto.tfvars, which tofu loads on its own and git ignores.
# infra/secrets.auto.tfvars.example is the template.

DEPLOY_GOALS := deploy project images apply plan logs
ifneq ($(filter $(DEPLOY_GOALS),$(MAKECMDGOALS)),)
ORG ?= $(shell ./scripts/fpcloud-org.sh)
endif
TAG ?= $(shell git rev-parse --short HEAD)

REPO := registry.cloud.fogpipe.com/$(ORG)/organizeparty
TF    := tofu -chdir=infra
TFVAR := -var org=$(ORG) -var image_tag=$(TAG)

require-org:
	@test -n "$(ORG)" || { echo "could not resolve the organization — see above, or pass ORG=<org-id>"; exit 1; }

# The whole deployment. Ordering is not cosmetic: the registry refuses a push
# to a repository path no project owns, so the project exists before the
# images do — and the apps cannot be created before their images are pushed.
.PHONY: deploy
deploy: project images apply

.PHONY: project
project: require-org
	$(TF) init -input=false
	$(TF) apply $(TFVAR) -target=fpcloud_project.organizeparty

.PHONY: images
images: require-org
	./scripts/fpcloud-docker-login.sh
	docker build -f op-webapi/Dockerfile -t $(REPO)/webapi:$(TAG) .
	docker build -f op-worker/Dockerfile -t $(REPO)/worker:$(TAG) .
	docker push $(REPO)/webapi:$(TAG)
	docker push $(REPO)/worker:$(TAG)

.PHONY: apply
apply: require-org
	$(TF) apply $(TFVAR)

.PHONY: plan
plan: require-org
	$(TF) plan $(TFVAR)

.PHONY: logs
logs: require-org
	fpcloud app logs webapi --org $(ORG) --project organizeparty --since 1h --follow

# Bump both fpcloud pins to the current release and regenerate the provider
# lock. The CLI, the provider and the control plane share one version number,
# and the platform refuses any client below its minimum — a floor that moves in
# jumps with no notice, so this is a thing you run, not a thing you react to.
# The version is read over plain HTTP rather than with `fpcloud version`,
# because the moment you need this most is the moment the pinned CLI is the one
# being refused. Read `fpcloud changelog` before committing: the bump is
# mechanical, judging what broke is not.
.PHONY: upgrade-fpcloud
upgrade-fpcloud:
	@v=$$(curl -fsS https://api.cloud.fogpipe.com/version | jq -r .latest_release); \
	case "$$v" in v[0-9]*) ;; *) echo "could not read the latest release"; exit 1 ;; esac; \
	echo "bumping both pins to $$v"; \
	sed -i "s|github:fogpipe/cloud-cli/v[0-9.]*|github:fogpipe/cloud-cli/$$v|" flake.nix; \
	sed -i "/fpcloud *= *{/,/}/s|version *= *\"[^\"]*\"|version = \"= $${v#v}\"|" infra/main.tf; \
	nix flake update fpcloud; \
	$(TF) init -upgrade -input=false; \
	echo; \
	echo "read what changed, then commit all four:"; \
	echo "  fpcloud changelog"; \
	echo "  git add flake.nix flake.lock infra/main.tf infra/.terraform.lock.hcl"

# --- Self-hosted deployment -----------------------------------------------
#
# The whole stack on one machine via docker-compose-prod.yml: its own postgres,
# pgbouncer, nginx and certbot next to the webapi and worker images on docker
# hub.

.PHONY: deploy-production
deploy-production:
	docker compose -f docker-compose-prod.yml up -d db
	./scripts/wait-for-db.sh docker-compose-prod.yml
	docker compose -f docker-compose-prod.yml exec db sqitch --chdir db deploy --verify
	docker compose -f docker-compose-prod.yml up --force-recreate -d webapi worker

.PHONY: backup-db
backup-db:
	./scripts/backup-database.sh

.PHONY: schedule-backup
schedule-backup:
	./scripts/schedule-backup.sh

.PHONY: run-certbot
run-certbot:
	./scripts/run-certbot.sh

.PHONY: push-docker-images
push-docker-images:
	./scripts/push-docker-images.sh

# --- Local development ----------------------------------------------------

.PHONY: deploy-database
deploy-database:
	docker compose up -d pgbouncer
	./scripts/wait-for-db.sh
	docker compose exec db sqitch --chdir db deploy --mode change --verify

.PHONY: start-dev-webapi
start-dev-webapi: deploy-database
	cabal run op-webapi

.PHONY: start-dev-worker
start-dev-worker: deploy-database
	docker compose up -d mailhog
	cabal run op-worker

.PHONY: build-frontend
build-frontend:
	./scripts/build-frontend.sh

.PHONY: access-database
access-database:
	./scripts/access-database.sh

.PHONY: deploy-migrations
deploy-migrations:
	docker compose exec db sqitch --chdir db deploy

.PHONY: run-tests
run-tests:
	docker compose up -d filehost
	cd frontend/test && npx playwright test --headed test.spec.ts --project chromium

.PHONY: lint
lint:
	hlint -X QuasiQuotes -X OverloadedRecordDot .

define GEN_CHARTS_QUERY
	create extension if not exists pg_statecharts_dev cascade;

	select fsm.gen_statechart_sqitch_migrations(
		source_path => '/repo/db/statechart',
		sqitch_plan_file_path => '/repo/db/sqitch.plan',
		recursive => true
	);
endef

export GEN_CHARTS_QUERY
.PHONY: gen-charts
gen-charts:
	docker compose exec db psql postgres://postgres:postgres@pgbouncer:6432/events -c "$$GEN_CHARTS_QUERY"
