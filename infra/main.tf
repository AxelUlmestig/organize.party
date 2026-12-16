# organize.party on Fogpipe Cloud. the platform terminates TLS, the managed
# database hands out its own pooled connection url and mounts the extensions,
# so there is no nginx, certbot, pgbouncer or custom postgres image here.

terraform {
  required_providers {
    fpcloud = {
      source  = "fogpipe/fpcloud"
      version = "= 0.310.0"
    }
  }

  backend "s3" {
    bucket = "tfstate-organizeparty-pdm-web"
    key    = "organizeparty/terraform.tfstate"
    region = "garage"

    endpoints = { s3 = "https://s3.cloud.fogpipe.com" }

    # Garage is S3-compatible, not AWS: there is no STS, no IMDS and no
    # account id to look up, and buckets are addressed by path.
    use_path_style              = true
    skip_credentials_validation = true
    skip_region_validation      = true
    skip_requesting_account_id  = true
    skip_metadata_api_check     = true

    use_lockfile = true
  }
}

provider "fpcloud" {
  # api_url and credentials come from FPCLOUD_API_URL / `fpcloud login`
}

variable "org" {
  type        = string
  description = "The Fogpipe organization's opaque id — the frozen one, not the readable name. It says which org the project lives in AND is what the registry path is built from, because nothing derives from the readable name any more: an image path spelled with the name resolves to no project and the push is refused. Frozen, so changing it is not something that happens to you."

  # tofu prompts for a variable with no default and accepts an empty answer, so
  # a bare `tofu apply` here reaches the provider with org = "" and fails on a
  # 404 naming a route rather than the missing value. Deploy through the
  # Makefile, which resolves it from your login.
  validation {
    condition     = var.org != ""
    error_message = "org is empty. Deploy with `make deploy`, which reads the organization from your login — or pass ORG=<org-id> when you belong to more than one."
  }
}

variable "host_label" {
  type        = string
  default     = ""
  description = "Pins the label the site is served on, under fogpipe.cloud. Empty takes the one the platform derives. Set it only for a deployment whose host predates a change to that derivation — the app stores its label, so it keeps serving a name the current rule would not produce."
}

variable "host" {
  type        = string
  description = "Custom domain to serve the site on. Empty serves it on var.host_label."
  default     = ""
}

variable "image_tag" {
  type        = string
  description = "Tag of the webapi and worker images in the fpcloud registry."

  # There is no tag to pick by hand: the images are built and pushed under the
  # current commit, and the apps are deployed on that same tag in one pass.
  validation {
    condition     = var.image_tag != ""
    error_message = "image_tag is empty. Deploy with `make deploy`, which builds, pushes and deploys the current commit — do not choose a tag from the registry."
  }
}

# Outbound mail, as four plain strings rather than one object: these carry the
# same names the worker reads them under and that .env spells them with, so
# there is one vocabulary for the relay across the app, local dev and CI, and
# nothing has to be assembled into a literal to be handed over.
#
# Deliberately left unconfigured by default: the defaults let the worker start
# but every send fails at the TLS handshake, because it validates the
# certificate of any server that isn't localhost, so only a real relay can
# serve it. Note that bounce handling only works with AWS SES, where the app
# learns about dead addresses from SES notifications over SNS.
#
# Being defaults, an unset one is silently accepted -- that is the point here,
# but it means a deploy meant to carry real credentials and missing one of
# these reports nothing and simply cannot send.
variable "smtp_server" {
  type    = string
  default = "smtp.invalid"
}

variable "smtp_port" {
  type    = string
  default = "587"
}

# sensitive, like the password: SMTP AUTH is the pair, and with SES the login
# is an IAM access key id. main.tf already treats it as one, putting it through
# fpcloud_secret and secret_env rather than plain env.
variable "smtp_login" {
  type      = string
  sensitive = true
  default   = "unconfigured"
}

variable "smtp_password" {
  type      = string
  sensitive = true
  default   = "unconfigured"
}

variable "offsite_backup" {
  description = <<-EOT
    Where to mirror database backups outside the platform. Unset, backups exist
    only on the cluster that runs the database.

    provider_type "aws" assumes an IAM role over OIDC and stores no key — set
    role_arn and region. provider_type "s3" signs with a static key against any
    S3 API — set endpoint, access_key_id and secret_access_key, and region where
    the provider wants one. schedule is a cron expression; unset means the mirror
    only runs when asked.
  EOT
  type = object({
    provider_type     = string
    bucket            = string
    region            = optional(string)
    prefix            = optional(string)
    schedule          = optional(string)
    role_arn          = optional(string)
    endpoint          = optional(string)
    access_key_id     = optional(string)
    secret_access_key = optional(string)
  })
  default   = null
  sensitive = true
}

# <app>-<project>-<org>-app is the label the platform derives for an app's
# default host, off the org's frozen id — not its readable name, which nothing
# derives from since it became renameable. A deployment older than that change
# still answers on the name-spelled label, because the app stores its own label
# rather than re-deriving it; var.host_label is how such a deployment says so.
locals {
  host_label   = var.host_label != "" ? var.host_label : "webapi-organizeparty-${var.org}-app"
  default_host = "${local.host_label}.fogpipe.cloud"
  host         = var.host != "" ? var.host : local.default_host

  host_mode = endswith(local.host, ".fogpipe.cloud") ? "on_demand" : "verified"
}

resource "fpcloud_project" "organizeparty" {
  org  = var.org
  name = "organizeparty"

  # smtp submission (port 587) is the only traffic that leaves the platform,
  # and the https policy only opens port 443
  egress = "all"
}

# Postgres 18 is required, extension images mount through
# `extension_control_path` which doesn't exist in earlier versions. citext and
# pgcrypto are not listed, the sqitch migrations `create extension` those
# themselves and would fail if they were pre-installed.
resource "fpcloud_database" "events" {
  project    = fpcloud_project.organizeparty.id
  name       = "events"
  version    = "18"
  extensions = ["pg_statecharts"]

  cpu     = "500m"
  memory  = "1Gi"
  storage = "10Gi"

  # the database ships every change to the platform's archive continuously, but
  # replaying it needs a base backup to start from. without one there is nothing
  # to restore, however healthy archiving looks
  backup = {
    enabled   = true
    schedule  = "0 3 * * *"
    retention = "30d"
  }
}

# The backups above live on the same cluster as the database, so they cover a bad
# migration but not the loss of the machine. This mirrors them to a bucket you
# own, and is off until you say where.
resource "fpcloud_database_backup_destination" "offsite" {
  count = var.offsite_backup == null ? 0 : 1

  database_id   = fpcloud_database.events.id
  provider_type = var.offsite_backup.provider_type
  bucket        = var.offsite_backup.bucket
  region        = var.offsite_backup.region
  prefix        = var.offsite_backup.prefix
  schedule      = var.offsite_backup.schedule

  # aws assumes a role over OIDC and holds no key; s3 signs with one
  role_arn          = var.offsite_backup.role_arn
  endpoint          = var.offsite_backup.endpoint
  access_key_id     = var.offsite_backup.access_key_id
  secret_access_key = var.offsite_backup.secret_access_key
}

# Photo uploads. The browser PUTs directly to the S3 API with a presigned url,
# the objects are served back through the bucket website since the S3 API
# refuses anonymous reads.
resource "fpcloud_bucket" "photos" {
  project         = fpcloud_project.organizeparty.id
  name            = "photos"
  website_enabled = true
}

# the page is on local.host and the upload PUT goes to the object store, without
# this the browser refuses to send it. Presigning doesn't cover the preflight
resource "fpcloud_bucket_cors" "photos" {
  bucket_id = fpcloud_bucket.photos.id

  # both, not just local.host: a custom domain does not stop the app answering
  # on its default one, and an upload from there would fail the preflight alone
  rule = [{
    allowed_origins = distinct(["https://${local.host}", "https://${local.default_host}"])
    allowed_methods = ["GET", "PUT", "HEAD"]
    allowed_headers = ["*"]
    expose_headers  = ["ETag"]
    max_age_seconds = 3600
  }]
}

# the Elm frontend is baked into the image and served by the same binary, one
# origin just like with nginx
resource "fpcloud_app" "webapi" {
  project  = fpcloud_project.organizeparty.id
  name     = "webapi"
  image    = "registry.cloud.fogpipe.com/${var.org}/organizeparty/webapi:${var.image_tag}"
  port     = 8081
  ingress  = "all"
  url_slug = var.host_label != "" ? var.host_label : null

  env = {
    HOST_URL  = "https://${local.host}"
    LOG_LEVEL = "LevelInfo"

    # the bucket's key is referenced below, its region and endpoint are plain config
    AWS_REGION  = fpcloud_bucket.photos.region
    S3_ENDPOINT = fpcloud_bucket.photos.endpoint
    S3_BUCKET   = fpcloud_bucket.photos.global_alias
    # where the bucket's objects are publicly readable
    S3_PUBLIC_BASE = fpcloud_bucket.photos.url
  }

  # a referenced secret is the variable's own value. referencing the database's
  # url is also what hands the app the database: the platform writes the grant to
  # the app's identity as the reference is written
  secret_env = {
    DATABASE_URL          = { secret = fpcloud_database.events.secrets["url"] }
    AWS_ACCESS_KEY_ID     = { secret = fpcloud_secret.webapi_photos_key_id.name }
    AWS_SECRET_ACCESS_KEY = { secret = fpcloud_secret.webapi_photos_secret_key.name }
  }

  # secret_env is written as part of the create, so DATABASE_URL is in the
  # environment the release command runs in
  release_command = ["sh", "-c", "sqitch --chdir /db deploy \"db:pg://$${DATABASE_URL#postgres://}\" --mode change --verify"]

  depends_on = [fpcloud_database.events]
}

# `type = worker`: no port, no ingress, no URL, it only holds a Postgres
# LISTEN connection open
resource "fpcloud_app" "worker" {
  project = fpcloud_project.organizeparty.id
  name    = "worker"
  image   = "registry.cloud.fogpipe.com/${var.org}/organizeparty/worker:${var.image_tag}"
  type    = "worker"

  env = {
    LOG_LEVEL      = "LevelInfo"
    SMTP_SERVER    = var.smtp_server
    SMTP_PORT      = var.smtp_port
    AWS_REGION     = fpcloud_bucket.photos.region
    S3_ENDPOINT    = fpcloud_bucket.photos.endpoint
    S3_BUCKET      = fpcloud_bucket.photos.global_alias
    S3_PUBLIC_BASE = fpcloud_bucket.photos.url
  }

  secret_env = {
    DATABASE_URL          = { secret = fpcloud_database.events.secrets["url"] }
    SMTP_LOGIN            = { secret = fpcloud_secret.smtp_login.name }
    SMTP_PASSWORD         = { secret = fpcloud_secret.smtp_password.name }
    AWS_ACCESS_KEY_ID     = { secret = fpcloud_secret.worker_photos_key_id.name }
    AWS_SECRET_ACCESS_KEY = { secret = fpcloud_secret.worker_photos_secret_key.name }
  }

  depends_on = [fpcloud_database.events]
}

# env is plain, a credential reaches an app only by reference to a secret
resource "fpcloud_secret" "smtp_login" {
  project = fpcloud_project.organizeparty.id
  name    = "smtp-login"
  value   = var.smtp_login
}

resource "fpcloud_secret" "smtp_password" {
  project = fpcloud_project.organizeparty.id
  name    = "smtp-password"
  value   = var.smtp_password
}

# A key per app, each half its own secret so the app gets it as two variables.
# Not fpcloud_bucket.photos.secrets: that is the bucket's owner credential, and
# the worker is meant to hold a read-only one.
resource "fpcloud_bucket_key" "webapi_photos" {
  bucket_id = fpcloud_bucket.photos.id
  name      = "webapi"
  read      = true
  write     = true
}

resource "fpcloud_secret" "webapi_photos_key_id" {
  project = fpcloud_project.organizeparty.id
  name    = "photos-webapi-key-id"
  value   = fpcloud_bucket_key.webapi_photos.access_key_id
}

resource "fpcloud_secret" "webapi_photos_secret_key" {
  project = fpcloud_project.organizeparty.id
  name    = "photos-webapi-secret-key"
  value   = fpcloud_bucket_key.webapi_photos.secret_access_key
}

# read only, the worker only checks whether uploads arrived
resource "fpcloud_bucket_key" "worker_photos" {
  bucket_id = fpcloud_bucket.photos.id
  name      = "worker"
  read      = true
  # unset is a grant, the key would write too
  write = false
}

resource "fpcloud_secret" "worker_photos_key_id" {
  project = fpcloud_project.organizeparty.id
  name    = "photos-worker-key-id"
  value   = fpcloud_bucket_key.worker_photos.access_key_id
}

resource "fpcloud_secret" "worker_photos_secret_key" {
  project = fpcloud_project.organizeparty.id
  name    = "photos-worker-secret-key"
  value   = fpcloud_bucket_key.worker_photos.secret_access_key
}

resource "fpcloud_domain" "organizeparty" {
  count = var.host != "" ? 1 : 0

  app_id = fpcloud_app.webapi.id
  domain = var.host
  mode   = local.host_mode
}

output "url" {
  value = "https://${local.host}"
}

output "photos_url" {
  value = fpcloud_bucket.photos.url
}

output "domain_verification" {
  value = var.host == "" || local.host_mode != "verified" ? null : {
    txt        = one(fpcloud_domain.organizeparty[*].verification_token)
    tls_status = one(fpcloud_domain.organizeparty[*].tls_status)
  }
}
