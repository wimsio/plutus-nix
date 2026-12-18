#!/usr/bin/env bash
# Run as normal user, from the installed workspace. Node runs while compiler setup executes.
set -euo pipefail
here=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)
root=$(cd -- "$here/.." && pwd -P)
cd "$root"
[[ $EUID != 0 ]] || { echo 'Run as your normal Ubuntu user.' >&2; exit 1; }
[[ -f coxy-plutus-nix.cabal && -f flake.lock ]] || { echo 'Install Studio into the Plutus project first.' >&2; exit 1; }
install_docker=0; install_nix=0; wallet=1; build=1; update=1; jobs=2
while (($#)); do
 case "$1" in
 --install-docker) install_docker=1;;
 --install-nix) install_nix=1;;
 --no-wallet) wallet=0;;
 --node-only) build=0;;
 --skip-update) update=0;;
 --jobs) shift; jobs=${1:?Missing job count};;
 --help) echo 'setup-preprod.sh [--install-docker] [--install-nix] [--node-only] [--no-wallet] [--skip-update] [--jobs N]'; exit 0;;
 *) echo "Unknown option: $1" >&2; exit 2;;
 esac;shift
done
[[ $jobs =~ ^([1-9]|1[0-6])$ ]] || { echo 'Jobs must be 1-16.' >&2; exit 2; }
if ! command -v docker >/dev/null; then
 [[ $install_docker == 1 ]] || { echo 'Docker missing. Re-run with --install-docker to authorize Ubuntu package installation.' >&2;exit 1; }
 sudo apt-get update
 sudo apt-get install -y docker.io ca-certificates curl
 sudo systemctl enable --now docker
fi
if ! docker info --format '{{.ServerVersion}}' >/dev/null 2>&1; then
 echo 'Docker is not reachable by this user. Start Docker; if using the docker group, grant access yourself and log out/in. Docker group is root-equivalent. No permissions were changed.' >&2;exit 1
fi
python3 "$here/preprod.py" --project "$root" start
if ((wallet)); then
 python3 "$here/preprod.py" --project "$root" create-wallet
fi
if ((build)); then
 # Reuse the existing installation and source-filtered pinned Nix runner.
 if ! bash "$here/nix-launch.sh" --version >/dev/null 2>&1; then
  [[ $install_nix == 1 ]] || { echo 'Nix missing. Node is running. Re-run with --install-nix to authorize the official installer.' >&2;exit 1; }
  command -v curl >/dev/null || { echo 'Install curl first.' >&2;exit 1; }
  tmp=$(mktemp); trap 'rm -f "$tmp"' EXIT
  curl --fail --silent --show-error --location --proto '=https' --tlsv1.2 https://nixos.org/nix/install -o "$tmp"
  sh "$tmp" --daemon
  rm -f "$tmp"; trap - EXIT
 fi
 options=()
 if [[ $update == 0 ]];then options+=(--skip-update);fi
 python3 "$here/setup-toolchain.py" --project "$root" --jobs "$jobs" "${options[@]}"
fi
python3 "$here/manage-preprod.py" --project "$root" finish
python3 "$here/preprod.py" --project "$root" status
printf '\nStart Studio: ./start-studio.sh\nThe node keeps syncing independently of the compiler and Studio. Test transactions require readiness and faucet funds.\n'
