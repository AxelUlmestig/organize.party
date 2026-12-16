# build the server
FROM haskell:9.10.3-bookworm AS build-server
WORKDIR /

# See op-webapi/Dockerfile: libpq-dev is the whole postgres requirement for a
# build, and the PGDG repository it used to come from was never needed.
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

# Named as targets rather than left as dependencies -- see op-webapi's copy.
# op-cache is absent because op-worker does not depend on it.
RUN cabal build op-worker op-db op-aws --only-dependencies

# op-worker depends on op-aws and op-db, and on neither op-webapi nor op-cache.
COPY op-worker/src /op-worker/src
COPY op-db/src /op-db/src
COPY op-aws/src /op-aws/src

# Build the executable
RUN cabal build op-worker

# Copy the actual binary from the dist directory, not the symlink
RUN cp $(cabal list-bin op-worker) /op-worker/worker-exe

# Create final minimal image
FROM debian:trixie-slim AS final
WORKDIR /

# Install runtime dependencies
RUN apt-get update && apt-get install -y \
    libpq5 \
    libgmp10 \
    zlib1g \
    libzstd1 \
    && rm -rf /var/lib/apt/lists/*

# Copy the server binary
COPY --from=build-server /op-worker/worker-exe /worker

USER nobody

CMD ["/worker"]
