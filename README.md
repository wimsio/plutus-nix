# Plutus Nix v1.2.8

**Coxy Plutus Local Studio and automated CLI for Cardano smart contracts**

<p align="center">
  <img src="./images/plutus-local-studio.png" alt="Coxy Plutus Studio" >
</p>

Build a Haskell validator, export a test script and run its tests with **GHC 9.6.7** and **Plutus 1.72.0.0**. Choose the command line for repeatable builds or the local browser interface for editing contracts and planning testnet transactions.

[Install](#installation) · [CLI](#automated-cli) · [Contracts](#contract-catalogue) · [Tests](#tests) · [Studio](#coxy-plutus-local-studio) · [Troubleshooting](#troubleshooting) · [Changes since v1.2.7](https://github.com/wimsio/plutus-nix/compare/v1.2.7...v1.2.8)

<p align="center">
  <img src="./images/cli.png" alt="Coxy Plutus Studio" >
</p>

| Workspace | Start here | Targets | Test suites |
| --- | --- | ---: | ---: |
| [Automated CLI 0.3.0](cli/) | `cd cli` then `bash start.sh --jobs 1` | 16 | 7 |
| [Coxy Plutus Local Studio 0.4.4](studio/) | `cd studio` then `bash start-studio.sh --external-node --build-mode nix` | 18 | 9 |

Each directory contains its own Cabal package, sources and Nix environment. **Edits in one workspace do not propagate to the other.** Run commands from the directory you intend to change. The root flake and [original lecture materials](code/wspace/lecture/) belong to the earlier workflow.

> **Development and testnet use only.** These examples include incomplete validators and research code. A successful build or passing test does not establish that a contract can safely hold funds. Read the [migration limitations](cli/docs/MIGRATION.md) before reusing code.

## Installation

### 1. Prepare Ubuntu and clone the release

Use a regular user account on x86-64 Ubuntu 24.04. The automated installer targets Debian-based Linux. For Windows, use Ubuntu under WSL2 with systemd enabled and keep the checkout in the Linux home directory. WSL2 has not been validated for this release.

Start with one build job on an 8 GB machine. Prefer 16 GB or more and plan for at least 80 GiB of free space for an uncached build. Actual storage varies. Internet access is needed for Nix, Hackage and the Cardano Haskell Packages repository (CHaP). Local compilation requires no wallet or running node.

```bash
sudo apt-get update
sudo apt-get install -y git curl ca-certificates python3
git clone --branch v1.2.8 https://github.com/wimsio/plutus-nix.git plutus-nix-v1.2.8
cd plutus-nix-v1.2.8
```

Cloning a tag gives you a detached checkout. Before editing, create a branch with `git switch -c work-v1.2.8`. If you already have a working checkout, you can keep it intact and create a separate directory with `git worktree add --detach ../plutus-nix-v1.2.8 v1.2.8` after fetching tags.

### 2. Install GHC 9.6.7 through Nix

From the repository root, choose **one** installation path. Nix supplies GHC, Cabal and the required native libraries inside the project shell. You can keep your existing system compiler.

**First installation** — run the bundled setup wrapper.

```bash
cd cli
chmod u+x plutus scripts/*.sh
bash start.sh --jobs 1
```

The wrapper calls `bash plutus setup`. It checks host tools, reuses working Nix or invokes the upstream installer, checks the compiler, updates package indexes, builds, exports and runs tests. Review installation prompts. Run the wrapper as your normal user. It can request administrator access for host packages or Nix installation.

**Existing Nix installation** — from the repository root, skip host setup.

```bash
cd cli
chmod u+x plutus scripts/*.sh
./plutus all --jobs 1
```

The CLI enables flakes for each invocation and accepts the cache settings in [flake.nix](cli/flake.nix). Review those settings before running it. The optional `--configure-caches` flag changes daemon configuration and is unnecessary for the default workflow.

### 3. Verify the compiler

From `cli/`, run the environment check and open the pinned shell.

```bash
./plutus doctor
./plutus shell
```

Inside that shell, run the following commands.

```bash
ghc --numeric-version
cabal --version
pkg-config --modversion libsodium libsecp256k1 libblst
exit
```

The first command should print **9.6.7**. A different compiler outside the shell is normal.

| Component | Release setting |
| --- | --- |
| Nix shell / compiler | `ghc96` / `ghc967` |
| GHC / base | 9.6.7 / 4.18.x |
| Plutus Core, Ledger API, Tx and Tx Plugin | 1.72.0.0 |
| Compiler plugin | `Plinth.Plugin` |
| Ledger language / UPLC target | Plutus V2 / 1.0.0 |
| Cabal package | `coxy-plutus-nix` 0.2.0.0 |

The repository tag, CLI, Studio and Cabal package have independent version numbers. See the [Nix shell](cli/nix/shell.nix) and [Cabal constraints](cli/cabal.project) for the pins.

<p align="center">
  <img src="./images/gui.png" alt="Coxy Plutus Studio" >
</p>


## Automated CLI

Run these commands in `cli/`. To repeat the full workflow, use `./plutus all --jobs 1`. To diagnose a failure, run only the stage you need.

| Command | Action |
| --- | --- |
| `./plutus help`, `./plutus version` | Show options or the CLI version |
| `./plutus bootstrap` | Install missing host tools and Nix without building |
| `./plutus doctor` | Check GHC, Cabal, pkg-config and native libraries |
| `./plutus targets` | List the CLI contract and test targets |
| `./plutus update` | Refresh Hackage and CHaP indexes |
| `./plutus build --jobs 1` | Build all components with tests enabled |
| `./plutus export --jobs 1` | Run the compiler smoke check and process every target |
| `./plutus test --jobs 1` | Run the seven Cabal suites independently |
| `./plutus all --skip-update --jobs 1` | Repeat with previously downloaded package indexes |
| `./plutus shell` | Enter the pinned development shell |
| `./plutus cabal …` | Pass arguments to Cabal inside the shell |
| `./plutus status`, `./plutus diagnostics` | Inspect the latest run or collect a local failure report |

### First exercise — build and test vesting

After setup, open [Vesting.hs](cli/src/targets/vesting/Vesting.hs). Find `mkVestingValidator` and inspect how the beneficiary signature is checked. Build the executable, run the corresponding tests and export to a fresh directory.

```bash
./plutus cabal build exe:compile-vesting -j1
./plutus cabal test test:vesting-tests -j1 --test-show-details=direct
mkdir -p artifacts
out=$(mktemp -d "$PWD/artifacts/vesting-XXXXXX")
./plutus cabal run exe:compile-vesting -- "$out"
ls -lh "$out"
```

Compare the result with [ParameterizedVesting.hs](cli/src/targets/parameterized-vesting/ParameterizedVesting.hs). An executable build produces a program. Running that program writes the example artifacts. Neither step submits a transaction.

Batch exports go to `cli/artifacts/run-*/`. Review `cli/logs/cli/run-*/` for the session log, stage results, `compile-summary.tsv` and `test-summary.tsv` when those stages run. The starter target reports `PASS_DECODE_ONLY`.

## Contract catalogue

Each target maps to a Cabal executable named `compile-<target>`. The first 16 are in both packages. The final two are registered only in [Studio’s Cabal file](studio/coxy-plutus-nix.cabal). Select a target to open its runner.

| Target | Purpose | Workspace |
| --- | --- | --- |
| [`escrow`](cli/app/escrow/Main.hs) | Study the original escrow spending conditions. | Both |
| [`escrow-v2`](cli/app/escrow-v2/Main.hs) | Compare the second escrow revision with the original. | Both |
| [`escrow-v3`](cli/app/escrow-v3/Main.hs) | Explore the third revision of the escrow validator. | Both |
| [`project-escrow`](cli/app/project-escrow/Main.hs) | Coordinate project-level escrow with related validators. | Both |
| [`milestone`](cli/app/milestone/Main.hs) | Model payment against a project milestone. | Both |
| [`dispute`](cli/app/dispute/Main.hs) | Evaluate the dispute branch of a project settlement. | Both |
| [`vesting`](cli/app/vesting/Main.hs) | Check the beneficiary signature and time conditions. | Both |
| [`parameterized-vesting`](cli/app/parameterized-vesting/Main.hs) | Apply vesting parameters before exporting a script. | Both |
| [`voting`](cli/app/voting/Main.hs) | Model voting rules and vote validation. | Both |
| [`auction`](cli/app/auction/Main.hs) | Explore bidding and auction settlement. | Both |
| [`amm`](cli/app/amm/Main.hs) | Study token reserves and automated market making. | Both |
| [`template`](cli/app/template/Main.hs) | Use a minimal validator as a starting point. | Both |
| [`universal`](cli/app/universal/Main.hs) | Compose configurable spending rules. | Both |
| [`lock-unlock`](cli/app/lock-unlock/Main.hs) | Exercise a lock and unlock flow. | Both |
| [`datred`](cli/app/datred/Main.hs) | Compare datum and redeemer values. Equality alone does not establish ownership. | Both |
| [`starter`](cli/app/starter/Main.hs) | Decode inputs in a teaching skeleton. No deployable script is exported. | Both |
| [`stableswap`](studio/app/stableswap/Main.hs) | Study a two-asset stable pool with an integer invariant witness. | Studio |
| [`v4-pool`](studio/app/v4-pool/Main.hs) | Explore a bounded-price pool with virtual reserves and controlled fees. | Studio |

Read the implementations under [CLI targets](cli/src/targets/) or [Studio targets](studio/src/targets/). Project escrow, milestone and dispute share [split types and helpers](cli/src/targets/split-common/). The original [Mint](code/wspace/lecture/Mint.hs) and [Donation](code/wspace/lecture/Donation.hs) lessons are separate from the automated targets.

**Version names matter.** Escrow V2 and V3 are revisions of an application. The `v4-pool` name describes a pool design. All three use the Plutus V2 ledger target. The [DEX research notes](studio/docs/DEX-POOLS.md) explain the limitations of the two pool models.

## Tests

| Cabal suite | Coverage | Workspace |
| --- | --- | --- |
| `escrow-tests` | Original escrow behavior | Both |
| `escrow-v2-tests` | Second escrow revision | Both |
| `escrow-v3-tests` | Third escrow revision | Both |
| `vesting-tests` | Vesting conditions | Both |
| `parameterized-vesting-tests` | Parameterized vesting conditions | Both |
| `teaching-tests` | Teaching modules and helpers | Both |
| `escrow-uplc-tests` | Compiled escrow code evaluated as UPLC | Both |
| `dex-pool-tests` | DEX pool arithmetic and rules | Studio |
| `dex-uplc-tests` | Compiled DEX scripts evaluated as UPLC | Studio |

From `cli/`, run the full suite or isolate compiled escrow evaluation.

```bash
./plutus test --jobs 1
./plutus cabal test test:escrow-uplc-tests -j1 --test-show-details=direct
```

For all nine suites, start from the repository root and use the Studio shell. This also works independently of the web interface.

```bash
cd studio
nix --extra-experimental-features 'nix-command flakes' develop .#ghc96
ghc --numeric-version
cabal update
cabal build all --enable-tests -j1
cabal test all -j1 --test-show-details=direct
exit
```

To isolate the DEX tests inside that shell, use `cabal test test:dex-pool-tests test:dex-uplc-tests -j1 --test-show-details=direct`. The UPLC suites exercise compiled code. They do not confirm live network acceptance.

### CLI self-test workaround for v1.2.8

The tagged [self-test](cli/scripts/cli-self-test.sh) copies `install.sh`, but the wrapper shipped as [start.sh](cli/start.sh). This affects the mock harness. Normal setup uses `start.sh`. From `cli/`, run the harness with a temporary link that is removed on exit.

```bash
(
  set -e
  ln -s start.sh install.sh
  trap 'unlink install.sh' EXIT
  ./plutus self-test
)
```

If `install.sh` already exists, the link command stops the block without replacing it. The harness simulates Nix and Cabal. Use the real suites above to validate Haskell changes.

## Coxy Plutus Local Studio

### Start a local editing session

From the repository root, run the launcher as your regular user.

```bash
cd studio
bash start-studio.sh --version
bash start-studio.sh --external-node --build-mode nix
```

Open **[http://127.0.0.1:8766](http://127.0.0.1:8766)** and keep the terminal open. This command skips managed node startup and leaves submission disabled. You can edit and build without a synced node. Chain queries require a working testnet connection. Press **Ctrl+C** to stop the server.

### First Studio workflow

1. Open **Prerequisites** and select **Check environment**. Check the Nix and compiler results before building.
2. In **Explorer**, open a vesting example. Use **Save source**, then **Compile**. Review the compiler output in **Console**.
3. Select **Test** and run the associated suite. Check the result before using any generated script.
4. Use **Designer** to describe a contract and its transaction requirements. Review the generated source before compiling.
5. Open **Blueprint** to import a CIP-57 JSON blueprint and inspect the datum and redeemer schemas.
6. Use **Transactions** to select inputs, outputs, fees and collateral. Review the unsigned transaction before any external signing step.

### Optional transaction runtimes

The built-in workflow is available without installing JavaScript SDKs. For experimental [Lucid Evolution](studio/plutus-studio/lucid/package.json) or [Helios](studio/plutus-studio/helios/package.json) builds, install Node.js 20 or newer and npm. Verify them with `node --version` and `npm --version`. In **Transactions**, use the matching **Install … SDK & check** control, select the runtime and review the generated transaction or exported source kit.

### Optional managed Preprod session

**The default launcher enables submission on Preprod.** Use this mode only when you intend to work with test transactions. Stop the editing session first. From `studio/`, run the following command.

```bash
bash start-studio.sh --build-mode nix
```

Use **Prerequisites** to check Docker and node dependencies. Check available disk space before starting a Dingo node or importing a Mithril snapshot. Use **Start / resume node** and wait for readiness before querying UTxOs. A running container alone does not establish sync. Use **Stop node** when finished. Do not delete existing volumes to resolve a startup delay.

For an existing node, use `--external-node` with `--network preprod` or `--network preview`, `--cardano-cli` and `--node-socket` pointing to your local installation. Run `bash start-studio.sh --help` for syntax. Keep Studio on loopback and exclude generated local state from commits.

## Troubleshooting

| Symptom | Next check |
| --- | --- |
| Wrong GHC version | Confirm the working directory, then run `./plutus doctor` in `cli/`. Use the project shell for manual Cabal commands. |
| Nix installed but unavailable | Reopen the terminal and run `nix --version`. For a systemd daemon installation, check `systemctl status nix-daemon`. |
| Permission denied in the export or test stage | From `cli/`, run `chmod u+x plutus scripts/*.sh`. The runners invoke the environment checker directly. |
| Package index missing | Run `./plutus update` before using `--skip-update`. Keep the release lock file and package constraints intact. |
| Build runs out of resources | Use one job. Check `df -h . /nix` and avoid running two builds at the same time. |
| Studio port is busy | For a different port use `bash start-studio.sh --external-node --port 8767`. Only one server can own a given workspace. |
| CLI cannot find a DEX test | Run the test from the Studio shell. Compare the [CLI manifest](cli/scripts/test-targets.txt) with the [Studio manifest](studio/scripts/test-targets.txt). |

## Documentation and contributions

- [Automated CLI reference](cli/docs/AUTOMATED-CLI.md) — use `bash start.sh` wherever older examples mention `install.sh`.
- [Migration notes](cli/docs/MIGRATION.md) and [DEX pool design](studio/docs/DEX-POOLS.md)
- [Changelog](CHANGELOG.md) · [Contributing](CONTRIBUTING.md) · [Security policy](SECURITY.md)

When reporting a build issue, include the workspace, component, compiler version and a short, redacted error excerpt. Keep machine-specific state and wallet data out of issue reports.

**Author** — Bernard Sibanda · Coxygen Global (Pty) Ltd  
**Project** — Pheidippides, rapid Plutus Application Development (rPAD)

The repository [LICENSE](LICENSE) contains the MIT license. Both [CLI](cli/coxy-plutus-nix.cabal) and [Studio](studio/coxy-plutus-nix.cabal) Cabal manifests declare Apache-2.0. 