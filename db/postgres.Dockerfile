FROM postgres:18

# sqitch to run the migrations, plus the PGXN client to fetch the extensions
# and make for it to build them with. PGXS already ships inside the server
# image, and because pg_statecharts is pure SQL there is no compiler and no
# server headers here. ltree is the only extension dependency and it ships
# with PostgreSQL itself.
RUN apt-get -qq update \
  && apt-get -qq --no-install-recommends install sqitch pgxnclient make \
  && rm -rf /var/lib/apt/lists/*

# Pinned rather than taking PGXN's latest stable, which is 0.2.0: that release
# reordered the arguments of some functions and db/ is still written against
# 0.1.0's signatures. Moving to 0.2.0 is its own change.
ARG PG_STATECHARTS_VERSION=0.1.0

# The runtime goes first because pgxnclient does not follow the dependency that
# pg_statecharts_dev declares in its META.json.
#
# pg_statecharts_dev is the half that reads and writes files on the database
# host; it is here because `make gen-charts` generates sqitch migrations from
# the .scxml files in db/statechart. A production-only image would not need it.
RUN pgxn install "pg_statecharts=${PG_STATECHARTS_VERSION}" \
  && pgxn install "pg_statecharts_dev=${PG_STATECHARTS_VERSION}"
