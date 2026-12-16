#!/usr/bin/env bash
# Refuse to start a deploy the platform would reject anyway.
#
# The CLI, the OpenTofu provider and the control plane share one version
# number, and the platform refuses any client below its minimum — a floor that
# moves in jumps, announced in the release that enforces it rather than ahead
# of it. Both pins are checked, because they can drift apart.
#
# The version is read over plain HTTP rather than with `fpcloud version`: when
# this check matters, the pinned CLI is the one being refused.
set -euo pipefail

read -r min latest < <(curl -fsS https://api.cloud.fogpipe.com/version \
  | jq -r '"\(.min_client_version) \(.latest_release)"')
min=${min#v}

cli=$(sed -n 's|.*fogpipe/cloud-cli/v\([0-9][0-9.]*\)".*|\1|p' flake.nix)
# matches `= 0.310.0`, `~> 0.288.0` or a bare version, inside the fpcloud block
provider=$(sed -n '/fpcloud *= *{/,/}/s|.*version *= *"[^0-9]*\([0-9][0-9.]*\)".*|\1|p' infra/main.tf)

status=0
for pin in "flake.nix:$cli" "infra/main.tf:$provider"; do
  where=${pin%%:*}; v=${pin#*:}
  if [ -z "$v" ]; then
    echo "::error::could not read the fpcloud version pinned in $where"
    status=1
  elif [ "$(printf '%s\n%s\n' "$min" "$v" | sort -V | head -1)" != "$min" ]; then
    echo "::error::$where pins $v, and the platform refuses anything below $min."
    echo "::error::Run 'make upgrade-fpcloud', read 'fpcloud changelog', commit the four files."
    status=1
  else
    echo "$where $v ok (floor $min, latest ${latest#v})"
  fi
done
exit $status
