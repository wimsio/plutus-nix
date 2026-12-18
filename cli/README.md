# Coxy Plutus Nix v0.2.0.0 + Automated CLI v0.3.0 — Multi-contract migration laboratory

**Scope: source migration and compilation feedback, not a production release.**

The original `plutus-nix(1).zip` has been migrated into a new, independent GHC 9.6.7 / Plutus 1.72.0.0 project. The previously tested escrow laboratory passed 45 normal tests and four real compiled-UPLC tests on the user's machine. This package incorporates those corrections and ports the remaining original Haskell contracts. The newly migrated modules have not been compiled in the delivery environment (GHC, Nix and Cabal are unavailable here). Run the build and tests below and report failures before consolidation.

## 1. Versions and important decisions

| Component | Pin |
|---|---|
| GHC | 9.6.7 (base 4.18.x) |
| Plutus Core / Tx / Tx Plugin / Ledger API | 1.72.0.0 |
| Compiler plugin | `Plinth.Plugin` |
| UPLC target | **1.0.0** explicitly |
| Ledger script language | Plutus V2 (including original application revisions EscrowV2 and EscrowV3) |
| Package indices | Hackage 2026-10-15T03:23:33Z; CHaP 2026-10-18T00:00:00Z |
| QuickCheck | 2.18.0.0 |

The latest library in the verified baseline is used; the output language is intentionally not changed to V3 or the compiler's default UPLC 1.2.0. Compatibility with existing V2 datums and redeemers is important. Changing ledger language would require rewriting contexts, wrappers, and off-chain transaction logic. Every exported script is decoded at PV10 and PV11 before writing its bytes. This is **not** live network validation or a security audit.

## 2. Automated installation — recommended

The CLI release preserves the uploaded `flake.lock` byte for byte, together
with the existing Cabal project and Haskell sources. Historical build logs
and generated artifacts are intentionally not distributed in this new archive.

For Ubuntu/Debian x86_64 (including WSL2 with systemd enabled), open a normal
user terminal in this directory:

```bash
bash start.sh --configure-caches --jobs 2
```

This installs missing host dependencies and Nix, checks GHC and the crypto
libraries, runs `cabal update`, `cabal build all --enable-tests`, the 16-target
export matrix and seven test suites. `--configure-caches` explicitly authorizes
adding the two signed binary caches from `flake.nix` to the system Nix daemon
and restarting it. Omit that flag if your caches are already configured, or
if you are not comfortable with system-wide cache trust. The installer may
request sudo authentication. No build is run as root.

```bash
./plutus help
./plutus all --skip-update --jobs 2
./plutus status
./plutus diagnostics
```

See [docs/AUTOMATED-CLI.md](docs/AUTOMATED-CLI.md) for the complete command
reference, troubleshooting, security decisions and validation scope.

### Manual alternative — reuse the environment that already works

Keep both your GHC 8.10.7 project and your working GHC 9.6.7 escrow project intact. Extract this ZIP into a new directory.

#### Option A: reuse the existing development shell

```bash
cd ~/coxy-plutus-escrow-ghc967
nix develop --accept-flake-config --no-write-lock-file
# Now inside the known-good Nix shell, enter the new directory:
cd ~/coxy-plutus-nix-ghc967-v0.2.0
./scripts/check-env.sh
```

This avoids re-resolving the Nix inputs, re-downloading the large CHaP archive, or changing the working environment. Cabal can fetch any new source dependencies needed by this project (notably the original Bech32 helper library). Do not copy `dist-newstyle` or `cabal.project.local` from the escrow project.

#### Option B: use this project's Nix shell

```bash
cd ~/coxy-plutus-nix-ghc967-v0.2.0
nix develop --accept-flake-config --no-update-lock-file --no-write-lock-file
./scripts/check-env.sh
```

The uploaded archive already contains a `flake.lock`. The CLI release preserves it unchanged, rather than inventing or updating a lock. Its full live evaluation remains to be verified. The flake inputs are the same as the previous escrow template and the narrowly scoped Apache-licensed `prettyprinter-configurable` metadata exception is included. The older upstream owner-name warnings can remain until consolidation. Do not globally enable unfree packages or run `nix flake update`.

The CHaP cutoff has been corrected to 18 October 2026, which includes the Plutus release published on 17 October. If package indices are genuinely missing on a fresh machine, run `cabal update` inside the Nix shell; normally reuse the existing indices. The test suites are enabled in `cabal.project`. There is no `compiled-eval` flag in this project, so do not pass the old `-fcompiled-eval` option.

## 3. Compile all contracts

```bash
./scripts/compile-all.sh
```

This runner first checks GHC and the crypto libraries, compiles/decodes a tiny smoke script, then builds each component separately with `-j1`. A failed contract does not stop later targets. If the compiler smoke itself fails it stops early because the environment is not ready. Artifacts are placed in a fresh `artifacts/run-.../` directory, and every build/export is logged. The exit status is nonzero if any target failed. To choose more parallel GHC jobs per target, set `COXY_JOBS=2` (not required).

Example of building a single contract and running its exporter:

```bash
cabal build exe:compile-escrow-v3 -j1
cabal run exe:compile-escrow-v3 -- artifacts/manual-escrow-v3
```

For raw Cabal build of everything (may stop on the first failure):

```bash
cabal build all --enable-tests -j1
```

### Target inventory

| Target | Original contract | Expected script files |
|---|---|---|
| `compile-escrow` | Escrow | 1 |
| `compile-escrow-v2` | EscrowV2 | 1 |
| `compile-escrow-v3` | EscrowV3 (app revision, still ledger V2) | 1 |
| `compile-project-escrow` | ProjectEscrowValidator | 1 |
| `compile-milestone` | MilestoneValidator | 1 |
| `compile-dispute` | DisputeValidator | 1 |
| `compile-vesting` | Vesting | 1 |
| `compile-parameterized-vesting` | ParameterizedVesting | 1 example |
| `compile-voting` | Voting | 1 example |
| `compile-auction` | AuctionContract | 1 example |
| `compile-amm` | AMM pool + LP mint/burn policy | 2 examples |
| `compile-template` | Template (owner-signature sample) | 1 example |
| `compile-universal` | Universal (spending + minting rules) | 2 examples |
| `compile-lock-unlock` | UniversalTestLockUnlock | 1 example |
| `compile-datred` | DatRed (12 identical original copies) | 1 demo |
| `compile-starter` | Generated ValidatorLogic + StarterUtilities | Decode only; intentionally no artifact |

Total: 16 contract targets; 17 possible test-only script envelopes from the 15 exporters. The shared split escrow types/helpers and teaching utilities have separate library build targets. All original Haskell files are mapped in `docs/source-inventory.tsv`, including every identical DatRed copy. The ZIP does not include original private configuration, `.git`, generated binary artifacts, or the JS builder versions; this is the Haskell compilation migration, not a wallet/dApp rewrite.

## 4. Run the tests

```bash
./scripts/test-all.sh
```

This runs seven suites separately: Escrow, EscrowV2, EscrowV3, vesting, parameterized vesting, teaching helpers and compiled-UPLC escrow evaluation. Original escrow V2/V3 unit and property suites that were omitted from the legacy aggregate test runner are now registered. `withMaxSuccess` is replaced by `withNumTests`, preserving counts. The previously working 45+4 tests are retained. Other tests are migration candidates. The original generated starter skeleton tests only contain placeholders or trivial assertions; they are preserved in `legacy-skeleton-tests/` but not reported as real security tests.

To run a single suite:

```bash
cabal test escrow-v3-tests --test-show-details=direct -j1
cabal test escrow-uplc-tests --test-show-details=direct -j1
```

The existing compiled escrow evaluator uses an official upstream test-only cost fixture and PV10. It prints the actual warning type and counts. Do not suppress, manually truncate, pad or reorder cost parameters. The fixture may still warn and must not be interpreted as live Preprod CPU/memory costing. Other validators receive script decode checks, not comprehensive compiled execution tests yet.

## 5. What to send back

```bash
./scripts/collect-errors.sh
cat logs/compile-summary.tsv
cat logs/test-summary.tsv
```

Send `logs/compile-summary.tsv`, `logs/test-summary.tsv`, and `logs/diagnostics.txt` after reviewing them. If a particular error needs context, send the relevant `logs/build-<target>.log`, `logs/export-<target>.log` or `logs/test-<suite>.log`. Do not send private keys, PINs, seed phrases, database credentials or environment dumps. Do not run `cabal clean`, delete your working lock, or change package versions just to fix a source error.

## 6. Artifacts and safety

Each successful export produces a `.plutus` text envelope, `.cbor.hex` and `.script-hash.hex` from the same ledger-serialized bytes. Every generated script is labelled TEST ONLY / NOT AUDITED. Parameter examples use synthetic public hashes and a synthetic deadline, not actual wallet credentials. **Do not fund sample addresses, even on Preprod, until the actual contract and parameters have passed their intended tests.** Do not use these newly compiled scripts to spend funds locked at old script hashes. Recompilation can change the hash even when constructor indices are identical. Split project, milestone and dispute hashes must be obtained from the same verified release and used consistently in datums.

Several original examples contain incomplete business/security rules. See `docs/MIGRATION.md`. Compile success is not a security approval. After the complete build matrix passes, consolidate the corrected source, actual `flake.lock`, and a tested `cabal.project.freeze`, then add full compiled evaluation, live cost parameters, adversarial tests, blueprint schemas and Preprod acceptance before wallet integration.
