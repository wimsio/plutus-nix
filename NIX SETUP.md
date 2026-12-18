# Nix setup for Plutus Nix v1.2.8

**GHC 9.6.7 · Plutus 1.72.0.0 · Ubuntu 24.04 x86-64**  
Bernard Sibanda · Coxygen Global (Pty) Ltd · 18 December 2026

Use this guide to install the development environment, compile a vesting validator, run the tests and open Coxy Plutus Local Studio. Local builds need internet access for the first download. They require no wallet, node, Docker installation or blockchain sync.

[Prepare](#1-prepare-the-host) · [Get the release](#2-get-the-release) · [Install](#3-install-nix-and-ghc-967) · [Verify](#4-verify-the-toolchain) · [Build and test](#5-build-export-and-test) · [Studio](#6-coxy-plutus-local-studio) · [Troubleshoot](#7-troubleshooting) · [References](#8-references)

## Choose your starting point

| Your situation | Recommended path |
| --- | --- |
| First Ubuntu installation | Follow sections 1–4. Use the automated setup in section 3A. |
| Nix already works | Keep your installation. Use section 3B from the release's `cli/` directory. |
| Existing checkout with local work | Create the separate Git worktree in section 2. Your current files stay in place. |
| Only want the browser editor | Install Python 3, get the release and start section 6. Complete section 3 before compiling. |
| A build failed | Run `./plutus status` from `cli/` before starting another run. See section 7. |

**Where commands run matters.** The release contains two independent Cabal projects. The repository root and the older `code/wspace/` tutorials use a different workflow.

| Directory | Purpose | Release contents |
| --- | --- | --- |
| [cli/](cli/) | Automated CLI 0.3.0 | 16 targets and 7 test suites |
| [studio/](studio/) | Coxy Plutus Local Studio 0.4.4 | 18 targets and 9 suites, including the DEX examples |

Both projects use the Nix shell named `ghc96`, which selects compiler `ghc967`. Nix makes GHC 9.6.7 available inside that shell. Your normal terminal can keep a different GHC version. Source edits and build results are separate in the two directories.

## 1. Prepare the host

Use Bash as your normal Linux user. The tagged CLI checks for **Linux x86_64**. Ubuntu 24.04 is the primary target. For an 8 GB machine start with one job. More memory helps with linking. Allow roughly 80 GiB for a cold build as a planning estimate. Actual usage depends on cached packages and can be higher. Node data requires additional space.

```bash
uname -sm
free -h
df -h "$HOME" /
if [ -d /nix ]; then df -h /nix; fi
sudo apt-get update
sudo apt-get install -y git curl ca-certificates xz-utils util-linux python3
```

Expect `Linux x86_64`. The host packages provide Git, HTTPS downloads, archive extraction, the `flock` utility and the Studio server's Python runtime. Avoid installing a second global compiler to satisfy the project.

### Windows with WSL2

Use Ubuntu in WSL2. This route has not been validated end to end for this release. In PowerShell, check `wsl --list --verbose` and confirm the distribution uses version 2. Inside Ubuntu, run `ps -p 1 -o comm=`. If it prints `systemd`, proceed. Otherwise, for a daemon installation follow [Microsoft's systemd instructions](https://learn.microsoft.com/en-us/windows/wsl/systemd). Merge the following into the existing `/etc/wsl.conf` boot section without overwriting other settings.

```ini
[boot]
systemd=true
```

Save work in **all** WSL distributions before running `wsl --shutdown` in PowerShell. Reopen Ubuntu and repeat the PID 1 check. Keep the checkout under your Linux home directory to avoid Windows mount permissions and slow file operations.

## 2. Get the release

Choose one of the following blocks. Both set `PROJECT` to the repository root for the current shell.

### Fresh checkout

```bash
cd "$HOME"
git clone --branch v1.2.8 https://github.com/wimsio/plutus-nix.git plutus-nix-v1.2.8
cd "$HOME/plutus-nix-v1.2.8"
export PROJECT="$PWD"
git describe --tags --exact-match HEAD
```

### Existing repository at ~/plutus-nix

If the separate release directory already exists, enter it and check its tag instead of creating it again.

```bash
cd "$HOME/plutus-nix"
git fetch origin tag v1.2.8
git worktree add --detach "$HOME/plutus-nix-v1.2.8" v1.2.8
cd "$HOME/plutus-nix-v1.2.8"
export PROJECT="$PWD"
git describe --tags --exact-match HEAD
```

Expect `v1.2.8`. A detached checkout is fine for running a release. To keep edits on a branch, run `git switch -c work-v1.2.8` once. When reopening a terminal, restore the path with `export PROJECT="$HOME/plutus-nix-v1.2.8"`. For another location, point it to the directory containing both `cli/` and `studio/`.

## 3. Install Nix and GHC 9.6.7

Prepare the CLI once. Some scripts invoke other scripts directly, so the executable bits matter even when using Bash.

```bash
cd "${PROJECT:?Set PROJECT as shown in section 2}/cli"
chmod u+x plutus scripts/*.sh
./plutus version
./plutus targets
```

Expect **Coxy Plutus Automated CLI 0.3.0**. This is the CLI version bundled in repository release v1.2.8. Choose **one** route below.

### A. Automated first installation

```bash
bash start.sh --jobs 1
```

The [wrapper](cli/start.sh) runs `bash plutus setup`. It checks host tools, reuses a working Nix installation or downloads the official installer, checks the store, enters the pinned shell, verifies the compiler, refreshes package indexes, builds, exports and tests. Review the installer prompts. Only system installation steps may request elevated privileges. Never run the whole build with `sudo`.

The CLI uses the project lock file without updating it and accepts the binary cache settings declared in [cli/flake.nix](cli/flake.nix). Review those settings before running. A first build can take considerable time. Leave the terminal open and watch for the current stage. If interrupted, use section 7 before reinstalling anything.

### B. Existing Nix installation

```bash
nix --version
nix --extra-experimental-features 'nix-command flakes' store ping
./plutus all --jobs 1
```

A successful store check means Nix can reach its store. The `doctor` stage verifies the project compiler separately. If the first two commands fail, use section 7. Avoid installing over an existing `/nix` directory.

### C. Install in stages and choose a Nix mode

For a new installation, `./plutus bootstrap` stops after checking the Nix store. Auto mode chooses the daemon when systemd is available and single-user mode otherwise. For an explicit choice, run **one** command from the table.

| Mode | Command | When to use it |
| --- | --- | --- |
| Automatic | `./plutus bootstrap` | Default for a fresh workstation |
| Multi-user | `./plutus bootstrap --nix-mode daemon` | Ubuntu with systemd and a shared, daemon-managed store |
| Single-user | `./plutus bootstrap --nix-mode single` | A personal Linux environment without systemd where a user-owned store is appropriate |

These options do not convert an existing installation. After bootstrap, reopen the terminal if prompted, restore `PROJECT`, return to `cli/` and run `./plutus all --jobs 1`. The first shell evaluation supplies GHC and Cabal. Bootstrap alone does not build the contracts.

If you manage Nix separately, use the [official installer](https://nixos.org/download/) and resume at route B. The CLI supplies `nix-command flakes` per invocation. No global feature change is necessary.

## 4. Verify the toolchain

From `cli/`, run the check and open a shell. Exit this shell before starting another CLI command because the outer CLI holds a workspace lock.

```bash
./plutus doctor
./plutus shell
```

Inside the newly opened shell, run the following checks.

```bash
ghc --numeric-version
cabal --version
pkg-config --modversion libsodium libsecp256k1 libblst
exit
```

| Check | Expected result |
| --- | --- |
| `ghc --numeric-version` | Exactly `9.6.7` |
| `cabal --version` | A Cabal version banner |
| `pkg-config` | Three library versions with no missing-package errors |
| `./plutus doctor` | `PASS: compiler and crypto libraries present` followed by a successful CLI result |

The [Cabal project](cli/cabal.project) pins Plutus Core, Ledger API, Tx and Tx Plugin to **1.72.0.0**. The package uses **base 4.18.x** and **Plinth.Plugin**. These examples target **Plutus V2 / UPLC 1.0.0**. Escrow V3 is an application revision.

## 5. Build, export and test

### Try one contract

After a successful update, use [Vesting.hs](cli/src/targets/vesting/Vesting.hs) as a small first exercise. Run from `cli/`. The last command lists the output from this run only.

```bash
./plutus cabal build exe:compile-vesting -j1
./plutus cabal test test:vesting-tests -j1 --test-show-details=direct
mkdir -p artifacts
out=$(mktemp -d "$PWD/artifacts/vesting-XXXXXX")
./plutus cabal run exe:compile-vesting -- "$out"
ls -lh "$out"
```

Building creates an executable. Running it writes example artifacts. Neither operation sends a blockchain transaction.

### Run individual stages

| Command in `cli/` | What it does |
| --- | --- |
| `./plutus help` | List commands and options |
| `./plutus update` | Refresh Hackage and CHaP package indexes |
| `./plutus build --jobs 1` | Run the aggregate Cabal build with tests enabled |
| `./plutus export --jobs 1` | Run the compiler smoke check and process all 16 targets |
| `./plutus test --jobs 1` | Run all seven suites, including compiled escrow UPLC evaluation |
| `./plutus all --skip-update --jobs 1` | Reuse existing indexes after a successful update. Other downloads may still be necessary. |
| `./plutus status` | Report the latest run and available summaries |
| `./plutus diagnostics` | Generate a local report for the latest run |

Check [targets](cli/scripts/targets.txt) and [test suites](cli/scripts/test-targets.txt) for exact names. The starter target is decode-only, so `PASS_DECODE_ONLY` is expected. Batch exports live under `cli/artifacts/run-*/`. Logs live under `cli/logs/cli/run-*/`. Match the run identifier before comparing outputs.

## 6. Coxy Plutus Local Studio

### Open the editor with submission disabled

Run in a normal terminal outside the CLI shell. Studio uses its own pinned builder.

```bash
cd "${PROJECT:?Set PROJECT as shown in section 2}/studio"
bash start-studio.sh --version
bash start-studio.sh --external-node --build-mode nix
```

Expect **Coxy Plutus Studio 0.4.4**. Open [http://127.0.0.1:8766](http://127.0.0.1:8766) on the same computer. Leave the terminal running. The `--external-node` option skips managed Preprod and leaves submission disabled unless explicitly enabled. You can edit, compile and test without connecting a node.

1. Open **Prerequisites → Check environment**. Check the compiler and Nix status independently from node status.
2. In **Explorer**, open the Studio copy of the vesting contract. Select **Compile** and review **Console**.
3. Select **Test** and run the matching suite. A successful server startup alone does not verify compilation.
4. Use **Designer** for contract requirements, **Blueprint** for CIP-57 JSON schemas and **Transactions** to review proposed transaction inputs and outputs.
5. To try the optional Lucid Evolution or Helios SDK, check `node --version` and `npm --version`. Studio requires Node.js 20 or newer and npm for these builds. Select the relevant SDK install and check control in **Transactions**.
6. Press **Ctrl+C** in the launcher terminal to stop the server.

### Verify the Studio package independently

Use this path if the editor opens but compilation fails. Stop any active Studio build first. From `studio/`, open the project's shell.

```bash
nix --extra-experimental-features 'nix-command flakes' develop .#ghc96
```

Inside the shell, confirm GHC prints `9.6.7` before continuing. Stop at the first failing command.

```bash
ghc --numeric-version
cabal update
cabal build all --enable-tests -j1
cabal test all -j1 --test-show-details=direct
exit
```

Studio adds `stableswap` and `v4-pool` to the [target list](studio/scripts/targets.txt). Its [nine suites](studio/scripts/test-targets.txt) include `dex-pool-tests` and `dex-uplc-tests`. To isolate them, run `cabal test test:dex-pool-tests test:dex-uplc-tests -j1 --test-show-details=direct` inside the Studio shell.

### Optional managed Preprod

**Running the launcher without `--external-node` selects managed Preprod and enables transaction submission.** Choose this mode only for deliberate testnet work. Stop the earlier Studio server, then run `bash start-studio.sh --build-mode nix` from `studio/`.

Check Docker, free disk space and existing node storage in **Prerequisites** before starting Dingo or importing a Mithril snapshot. Use **Start / resume node** and wait for sync and readiness before querying UTxOs. A running container can still be behind. Use **Stop node** when finished. Closing the browser does not establish that the node has stopped.

To use an existing node instead, see `bash start-studio.sh --help`. Use `--external-node` with the matching network, CLI executable and socket. Keep the dashboard on loopback. Do not publish local state, wallet files or diagnostic archives.

## 7. Troubleshooting

### Find the first failed stage

From `cli/`, capture the current result **before** starting another automated run. A new run changes which logs `status` and `diagnostics` select.

```bash
./plutus status
./plutus diagnostics
```

In the reported run directory, start with `nix-session.log` if the shell never opened. Otherwise find the first failed stage in `stages.tsv` and open the corresponding `stage-*.log`. For individual failures use `compile-summary.tsv` or `test-summary.tsv`. A failed aggregate build may still be followed by successful individual checks. The final exit code and first failure both matter.

### Nix installation and store

| Symptom | Recovery |
| --- | --- |
| `nix: command not found` after installation | Reopen the terminal. If necessary, load the matching profile below. Run `nix --version` again. |
| `Existing /nix without a working client` | Check the profile and daemon before retrying. The CLI deliberately refuses to install over an existing store. |
| Daemon socket refused or missing | For a multi-user installation, run the systemd checks below. Single-user Nix has no daemon requirement. |
| Permission denied on the store | Verify the installation mode, store connection and shell profile. Avoid changing ownership of the entire store or running a build as root. |
| Installer reports a shell-profile backup conflict | Stop. Identify the exact profile and backup named by the installer. Preserve both, review prior installation changes locally and follow the repair instructions for your installer. Do not delete backup files in bulk. |
| `experimental Nix feature … is disabled` | Add `--extra-experimental-features 'nix-command flakes'` immediately after `nix`, as in section 6. The CLI already supplies it. |
| `git+file` or missing flake source | Confirm the workspace with `pwd` and `git status --short`. Check that required files are tracked. For an unchanged release, use the CLI's source snapshot or a fresh worktree. Avoid staging the entire directory. |

**Activate an existing installation** in the current Bash session. The following chooses the first available standard installer profile.

```bash
if [ -r /nix/var/nix/profiles/default/etc/profile.d/nix-daemon.sh ]; then
  source /nix/var/nix/profiles/default/etc/profile.d/nix-daemon.sh
elif [ -r "$HOME/.nix-profile/etc/profile.d/nix.sh" ]; then
  source "$HOME/.nix-profile/etc/profile.d/nix.sh"
elif [ -r "$HOME/.local/state/nix/profiles/profile/etc/profile.d/nix.sh" ]; then
  source "$HOME/.local/state/nix/profiles/profile/etc/profile.d/nix.sh"
fi
nix --version
nix --extra-experimental-features 'nix-command flakes' store ping
```

**Check a multi-user systemd installation** on Ubuntu.

```bash
ps -p 1 -o comm=
systemctl status nix-daemon.socket nix-daemon.service --no-pager
journalctl -u nix-daemon.service -n 40 --no-pager
```

An inactive service can be normal when the socket is listening. If the socket unit is installed but stopped, use `sudo systemctl start nix-daemon.socket` and repeat the store check. If the unit is missing, confirm your installation mode first. On WSL2, revisit section 1. Inspect diagnostic output locally before sharing excerpts.

### Compiler, dependencies and downloads

| Symptom | What to check next |
| --- | --- |
| `expected GHC 9.6.7`, missing GHC or incompatible `base` | Leave any unrelated shell. From `cli/`, run `./plutus doctor`. In Studio use `--build-mode nix`. Check that the root flake was not selected accidentally. |
| Missing `libsodium`, `libsecp256k1` or `libblst` | Run the section 4 checks inside the pinned shell. If they fail, inspect the first Nix dependency error before changing system packages. |
| Cabal cannot resolve Plutus packages | Run `./plutus update` and check both Hackage and CHaP. Verify the tagged `cabal.project` and `flake.lock`. Keep the compiler and dependency pins intact. |
| `cabal.project.local exists` | The CLI refuses local overrides. Preserve the existing workspace and use a clean release worktree for comparison. |
| TLS certificate, download timeout or proxy error | Check system time, CA certificates, DNS and connectivity to the failing host. Retry only the failed stage. Keep HTTPS verification enabled. |
| Cache ignored or unexpected source builds | The daemon may decline project cache settings. Review [the flake](cli/flake.nix). On a machine you administer, `./plutus bootstrap --configure-caches` explicitly adds the two bundled cache trust settings and restarts the Nix daemon. This affects other users and jobs. Skip it on shared systems without approval or single-user Nix. |
| Build killed, linker fails or disk space runs out | Check `free -h`, `df -h . /nix /tmp` and the first linker message. Stop competing builds and retry with one job. For a missing output path, confirm its parent directory is writable. Keep node volumes and existing Nix generations intact. |

### CLI and Studio

| Symptom | Recovery |
| --- | --- |
| `install.sh: No such file or directory` | The v1.2.8 wrapper is `cli/start.sh`. Use `bash start.sh --jobs 1` for setup. See the separate self-test workaround below. |
| `Permission denied` in `scripts/check-env.sh` | From `cli/`, run `chmod u+x plutus scripts/*.sh`. Check for a non-executable mount if the error persists. |
| `Another Plutus CLI session is active` | Exit the previous `./plutus shell` or wait for the active build. The lock is released when the owning process exits. |
| `Missing or symlinked project file` | Check the release directory and restore the expected regular files using a clean worktree. The CLI rejects symlinked source inputs. |
| Studio cannot import a Python module or find `catalog.json` | Keep all of `studio/plutus-studio/` together. Launch via `studio/start-studio.sh` from the complete checkout. |
| Browser refuses the connection | Check that the launcher is still running. Use the exact loopback URL printed by the server. An alternative is `bash start-studio.sh --external-node --build-mode nix --port 8767`. |
| Another Studio instance owns this project | Return to the first terminal and stop that instance with Ctrl+C. Changing ports alone does not release the workspace lock. |
| Studio compiles but node queries fail | Check the selected testnet, node readiness and socket. Offline editing does not configure a node. A node sync failure is separate from the compiler installation. |
| DEX suite is missing | Use the Studio package from section 6. The automated CLI package includes only the seven core suites. |

### Optional mock self-test

The tagged [test harness](cli/scripts/cli-self-test.sh) expects the older filename `install.sh`. From `cli/`, use a temporary link in a subshell. The block stops if that name already exists and removes only the link it created.

```bash
(
  set -e
  ln -s start.sh install.sh
  trap 'unlink install.sh' EXIT
  ./plutus self-test
)
```

The expected final message is `ALL CLI MOCK TESTS PASSED (not real Plutus compilation)`. This exercises command handling and failure recovery using simulated Nix and Cabal. Run the actual suites in sections 5 and 6 to validate the contracts. No example should be treated as audited for mainnet.

## 8. References

- [Release source](https://github.com/wimsio/plutus-nix/tree/v1.2.8) · [Changes from v1.2.7](https://github.com/wimsio/plutus-nix/compare/v1.2.7...v1.2.8)
- [CLI implementation](cli/plutus) · [Environment checks](cli/scripts/check-env.sh) · [Nix compiler definition](cli/nix/shell.nix)
- [Studio launcher](studio/start-studio.sh) · [Studio Nix environment](studio/nix/shell.nix) · [DEX pool notes](studio/docs/DEX-POOLS.md)
- [Contract migration limitations](cli/docs/MIGRATION.md) · [Official Nix installation](https://nixos.org/download/) · [WSL systemd setup](https://learn.microsoft.com/en-us/windows/wsl/systemd)
