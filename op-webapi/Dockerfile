# build the server
FROM haskell:9.10.3-bookworm AS build-server
WORKDIR /

# libpq-dev is the only postgres piece a build needs: it carries the headers and
# the .so that postgresql-libpq links against. Bookworm's is 15, and the runtime
# image's libpq5 is 17 — which is the safe direction, since libpq.so.5 only ever
# gains symbols. The server package and the PGDG repository that used to be here
# were never needed to compile anything.
RUN apt-get update && apt-get install -y \
    ca-certificates \
    libgmp10 \
    libpq-dev \
    zlib1g-dev \
    libzstd-dev \
    pkg-config \
    && rm -rf /var/lib/apt/lists/*

# Ahead of the COPYs: the package index does not depend on this project, so
# fetching it belongs in a layer that a touched .cabal file cannot invalidate.
RUN cabal update

COPY op-webapi/op-webapi.cabal /op-webapi/
COPY op-cache/op-cache.cabal /op-cache/
COPY op-db/op-db.cabal /op-db/
COPY op-worker/op-worker.cabal /op-worker/
COPY op-aws/op-aws.cabal /op-aws/
COPY cabal.project /
COPY cabal.project.freeze /

# Every local package this image builds is named as a TARGET, not left to be
# picked up as a dependency: `--only-dependencies` builds a local dependency
# rather than skipping it, and their sources are not copied until below.
RUN cabal build op-webapi op-cache op-db op-aws --only-dependencies

# op-webapi depends on op-aws, op-cache and op-db. op-worker's sources are not
# in that graph, so copying them here only cost the dependency layers their
# cache every time the worker changed.
COPY op-webapi/src /op-webapi/src
COPY op-cache/src /op-cache/src
COPY op-db/src /op-db/src
COPY op-aws/src /op-aws/src

# Build the executable
RUN cabal build op-webapi

# Copy the actual binary from the dist directory, not the symlink
RUN cp $(cabal list-bin op-webapi) /op-webapi/webapi-real

# build the frontend
FROM node:24-alpine AS build-frontend
WORKDIR /

RUN apk update && apk add --no-cache curl make

# 0.19.2 publishes an official arm64 binary, so the third-party fork that
# used to cover that architecture is no longer needed
ARG ELM_VERSION=0.19.2
RUN ARCH=$(uname -m) && \
    case "$ARCH" in \
      x86_64)  ELM_ARCH=linux-x64 ;; \
      aarch64) ELM_ARCH=linux-arm ;; \
      *) echo "Unsupported architecture: $ARCH"; exit 1 ;; \
    esac && \
    ELM_URL="https://github.com/elm/compiler/releases/download/${ELM_VERSION}/elm-${ELM_VERSION}-${ELM_ARCH}.gz" && \
    curl -L -o elm.gz "$ELM_URL" && \
    gunzip elm.gz && \
    chmod +x elm && \
    mv elm /usr/local/bin/
RUN npm install -g uglify-js

COPY frontend/ /frontend/
COPY scripts /scripts

RUN rm frontend/index.html || true
RUN ./scripts/build-frontend.sh --optimize

# Create final minimal image
FROM debian:trixie-slim AS final
WORKDIR /

# Install runtime dependencies
RUN apt-get update && apt-get install -y \
    libpq5 \
    libgmp10 \
    zlib1g \
    libzstd1 \
    sqitch \
    libdbd-pg-perl \
    postgresql-client \
    && rm -rf /var/lib/apt/lists/*

# Copy the server binary
COPY --from=build-server /op-webapi/webapi-real /webapi

# Copy the frontend files
COPY --from=build-frontend /frontend/index.html /frontend/index.html
COPY --from=build-frontend /frontend/static/ /frontend/static/

COPY db /db

USER nobody

CMD ["/webapi"]
