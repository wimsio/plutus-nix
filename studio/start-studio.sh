#!/usr/bin/env bash
set -euo pipefail
root=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)
for a in "$@"; do
 if [[ $a == --version || $a == --help ]]; then exec python3 "$root/plutus-studio/server.py" --project "$root" "$@";fi
done
args=(); external=0
for a in "$@"; do if [[ $a == --external-node ]]; then external=1;else args+=("$a");fi;done
if [[ $external == 0 ]]; then
 for a in "${args[@]}"; do case "$a" in --network|--network=*|--cardano-cli|--cardano-cli=*|--node-socket|--node-socket=*) echo 'Managed Preprod is selected. Use --external-node for another node.' >&2;exit 2;; esac;done
 # Launch dashboard even with missing prerequisites. Never restart a legacy node while recovery is active.
 exec python3 "$root/plutus-studio/server.py" --project "$root" --managed-preprod --enable-submit "${args[@]}"
fi
exec python3 "$root/plutus-studio/server.py" --project "$root" "${args[@]}"
