# Coxy Plutus Automated CLI v0.3.0

## 1. Purpose and environment

A one-command bootstrap and development CLI for the supplied Coxy Plutus Nix
project (Cabal package version 0.2.0.0). The contract code, Nix flake and lock,
Cabal constraints and target language are unchanged. This is not a Plutus V4
migration and does not make any example contract safe to deploy.

| Component | Preserved setting |
|---|---|
| Compiler | GHC 9.6.7 (`ghc967` Nix dev shell) |
| Plutus Core, Ledger API, Tx, Tx Plugin | 1.72.0.0 |
| Plugin | `Plinth.Plugin` |
| UPLC target | 1.0.0; existing ledger scripts are V2 |
| Hackage index state | 2026-10-15T03:23:33Z |
| CHaP index state | 2026-10-18T00:00:00Z |
| QuickCheck | 2.18.0.0 |
| Contract targets | 16; starter is decode-only |
| Test suites | 7, including compiled-UPLC escrow tests |

### Host requirements

- Primary target: Ubuntu 24.04 / Debian-compatible x86_64 Linux, Bash, normal
  user with sudo privileges when installing host packages or Nix.
- WSL2 on x86_64 Windows: use an Ubuntu/Debian distribution with systemd
  enabled for the recommended daemon install. Store the source under the
  Linux filesystem (for example `~/plutus/`), not `/mnt/c` if possible.
  WSL2 has not been live-tested. Native Windows, macOS, ARM and other Linux
  distributions are not supported/tested by this release.
- Internet access to the official Nix installer, GitHub inputs, Hackage,
  CHaP and available Nix binary caches. No API keys or wallet needed.
- As planning guidance, 8 GB RAM with one job can be attempted; 16 GB or more
  is preferable. Reserve generous space (80+ GiB is a planning allowance,
  not a measured requirement); uncached Haskell builds can need much more.
  The CLI warns if less than 40 GiB is free under `/nix`.
- A working existing Nix installation is reused. No global GHC, GHCup, Cabal,
  Stack or separate crypto-library installation is needed: Nix supplies
  those required by the pinned environment. Cabal may still download
  packages not already in its store.

## 2. First installation

Extract the ZIP into a new directory; retain your original project.

```bash
unzip plutus-nix-967-cli-v0.3.0.zip
cd plutus-nix-967-cli-v0.3.0
bash install.sh --configure-caches --jobs 2
```

`install.sh` calls `./plutus setup`. It installs missing `curl`, `git`, `xz`,
`flock` and CA certificates through apt if necessary, downloads the official
Nix installer over HTTPS into a temporary file, runs it in the appropriate
mode, activates its profile in the same process, checks that the Nix store
responds, then enters the exact project dev shell. The upstream installer
selects the Nix version; the Plutus toolchain inputs are pinned by the supplied
lock. The official installer manages system users, its own store and profile
changes. It can request sudo authentication and confirmations. `--yes` requests
a non-interactive apt and upstream Nix install, but does not bypass sudo.

`--configure-caches` is a deliberate opt-in to the **two** additional public
cache endpoints and public signing keys already specified in the supplied
flake. It writes `/etc/nix/coxy-plutus-caches.conf`, adds a single include to
`/etc/nix/nix.conf` if absent, and restarts `nix-daemon.service`. This is a
system-wide trust change; only use it if you trust those cache operators.
It may interrupt other active Nix builds. The CLI never grants `trusted-users`
privileges, disables signature verification, or disables sandboxing. Without
this option the CLI accepts the flake's own settings; a multi-user daemon
may ignore them for an untrusted client, resulting in expensive source builds.
On single-user Nix, omit `--configure-caches`.

For an already working Nix installation, avoid system-wide changes:

```bash
bash install.sh --skip-update --jobs 2
```

`--skip-update` assumes Hackage/CHaP indices are already available. Without
it the default full workflow runs `cabal update`. If only the host and Nix
installation are desired, run `./plutus bootstrap`.

## 3. Exact workflow

| Stage | Action |
|---|---|
| 1 | Reuse/install prerequisites and Nix (`setup`/`bootstrap` only). |
| 2 | Create a temporary allowlisted Nix source snapshot and enter `#ghc96`. |
| 3 | Verify exact GHC 9.6.7, Cabal, pkg-config, libsodium, libsecp256k1 and libblst. |
| 4 | `cabal update` (unless `--skip-update`). Both configured indices are updated; the historical index-state pins remain unchanged. |
| 5 | `cabal build all --enable-tests -jN`. |
| 6 | Compile and run `plutus-smoke`; build shared libraries and the 16 contract targets separately; run their exporters. |
| 7 | Run the seven test suites independently with `--test-show-details=direct`. |
| 8 | Write logs, summaries, and final status. Return nonzero if any required stage fails. |

Nix is invoked with `--extra-experimental-features 'nix-command flakes'`,
`--accept-flake-config`, `--no-update-lock-file`, and `--no-write-lock-file`.
The explicit path-based snapshot avoids requiring a Git checkout or copying
`dist-newstyle`, `.git`, logs, artifacts, `.env`, or unrelated configuration
into the Nix store. The snapshot contains known project metadata and `.hs`
files from `src/`, `app/`, `smoke/`, `test/`. The actual Cabal commands run in
the original project directory, using its existing `dist-newstyle` and
user-level Cabal store. The snapshot is removed on exit; Nix store objects
and Cabal caches remain available for future builds. Do not edit sources
concurrently with a running CLI. If the project gains non-Haskell source
inputs (e.g. data files or C sources), extend the snapshot allowlist first.

The CLI refuses a `cabal.project.local` override rather than reading or silently
using it. Move that file aside yourself if you intentionally want the pinned
configuration. An existing `cabal.project.freeze` is included in the snapshot
and used by Cabal; the original project does not include one. Source symlinks
are rejected. No dependency versions are upgraded automatically.

A failed environment check or index update stops the pipeline. A failed
aggregate build still triggers individual compile/export/test attempts for
more actionable feedback. A failed smoke run blocks exports; test suites are
still attempted by `all`. No stage or failed component is reported as PASS.

## 4. Command reference

| Command | Purpose |
|---|---|
| `./plutus setup` | Bootstrap and all stages |
| `./plutus bootstrap` | Only install prerequisites and Nix |
| `./plutus all` | All build/export/test stages; assume Nix installed |
| `./plutus doctor` | Realize dev shell and check versions and crypto libs |
| `./plutus update` | Refresh Cabal repository indices |
| `./plutus build` | Build all components, including tests |
| `./plutus export` | Smoke check, individual builds, and contract exports |
| `./plutus test` | Seven test suites |
| `./plutus shell` | Enter interactive Bash with pinned GHC/Cabal |
| `./plutus cabal ARG...` | Run Cabal in pinned environment, pass args unchanged |
| `./plutus targets` | Print targets and test suites |
| `./plutus status` | Print most recent automated run and stage summaries |
| `./plutus diagnostics` | Generate a local filtered diagnostic report |
| `./plutus self-test` | Exercise orchestration with mock tools, no network |
| `./plutus version` | CLI version |
| `./plutus help` | Usage |

Examples:

```bash
./plutus doctor
./plutus build --jobs 2
./plutus export --jobs 1
./plutus test --jobs 2
./plutus all --skip-update --jobs 2
./plutus cabal build exe:compile-escrow-v3 -j1
./plutus cabal test escrow-uplc-tests --test-show-details=direct -j1
./plutus shell
# In the Nix shell:
ghc --version
cabal --version
exit
```

The default is one job; `COXY_JOBS` or `--jobs N` overrides it (CLI option
wins). The CLI also limits Nix build jobs/cores. For low-memory devices use 1.
For the original installer's headless mode (not passwordless):

```bash
bash install.sh --yes --configure-caches --jobs 1
```

If WSL2/systemd is unavailable, an explicit single-user Nix install is possible
with `./plutus setup --nix-mode single` on supported Linux systems, but offers
weaker isolation. Do not use it for shared/untrusted machines. `--nix-mode`
only selects the mode of a **new** Nix installation; existing installs are reused.

## 5. Output and recovery

Each automated invocation creates a private log directory:

```text
logs/cli/
  latest                     # name of latest run, not a symlink
  run-YYYYMMDDTHHMMSS-PID/
    result                    # overall PASS or FAIL; absent if interrupted
    stages.tsv                # stage events, exit codes
    nix-session.log           # Nix evaluation + stage output
    stage-doctor.log
    stage-update.log
    stage-build.log
    stage-export.log
    stage-test.log
    environment.log
    compile-summary.tsv
    test-summary.tsv
    build-*.log
    export-*.log
    test-*.log
    diagnostics.txt           # auto on failure, or via diagnostics command
artifacts/
  run-YYYYMMDDTHHMMSS-PID/      # fresh exporter output
```

Files only appear for stages actually executed. Host installation output
before the Nix session is printed to your terminal. An interrupted run may
lack the final result. The project lock prevents simultaneous CLI sessions
from modifying the same build tree; it does not protect against separate
manual Cabal commands. The `cabal` and `shell` commands are not automatically
logged. Logs are local, not uploaded; compiler output can contain local paths
or source excerpts. Review diagnostics manually before sharing. No wallet,
seed phrase, private key, credential, database configuration or shell history
is requested, scanned or exported by this CLI. Do not place secrets in the
project source or build environment.

### Common errors

| Symptom | Action |
|---|---|
| `Nix not found` | `./plutus bootstrap`, then open a new terminal if needed. |
| Existing `/nix` but no client | Activate/repair the existing installation; the script will not reinstall over it. |
| Daemon cannot connect | Check `systemctl status nix-daemon.socket nix-daemon.service` on a systemd installation. |
| Ignored substituter / cache key warnings | Review the supplied flake cache trust; if appropriate, `./plutus bootstrap --configure-caches`. No need to grant root-like Nix privileges. |
| Lock update required | Stop. Inspect the supplied lock and flake with the maintainer; do not blindly run `nix flake update`. |
| GHC mismatch or missing crypto lib | Use `./plutus doctor` rather than a global GHC or global apt crypto packages. |
| Cabal update/solver failure | Check network/CHaP and Hackage access; use `./plutus update`. Keep the exact index-state and Plutus pins. |
| Out of memory | Retry with `--jobs 1`; review RAM/swap and disk. |
| Aggregate build or test failure | `./plutus status`, `./plutus diagnostics`; use `./plutus cabal build exe:compile-NAME -j1` for the affected target. |
| Local project override | Move `cabal.project.local` aside yourself; do not send it to support. |

Do not run `cabal clean`, `nix store gc`, or delete `dist-newstyle` by default.
Repeated runs reuse caches and build incrementally; no destructive clean is
included. Exported contract scripts remain **TEST ONLY / NOT AUDITED**.

## 6. Validation and references

Run `./plutus self-test` to exercise shell orchestration with synthetic tools.
It does not install anything, require network, compile Haskell or generate
usable scripts. Actual Nix evaluation and Haskell/Plutus compilation must be
performed on the target machine. See `VALIDATION.md` and
`docs/CLI-TEST-RESULTS.txt` for release verification.

- Official Nix installation: https://nix.dev/install-nix
- Nix develop flags: https://nix.dev/manual/nix/2.33/command-ref/new-cli/nix3-develop
- Cache trust: https://nix.dev/guides/recipes/add-binary-cache.html
- Cabal commands: https://cabal.readthedocs.io/en/latest/cabal-commands.html
