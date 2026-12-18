# Automated CLI v0.3.0 — release validation

- All original Haskell sources, `flake.nix`, `flake.lock`, `nix/shell.nix`, and `cabal.project` retained unchanged from the upload.
- All shell scripts checked with `bash -n`.
- CLI workflow exercised with mocked Nix/GHC/Cabal/pkg-config and the real orchestration scripts; see `docs/CLI-TEST-RESULTS.txt`.
- No actual Nix installation, Nix flake evaluation, Cabal solver run, Haskell compilation, contract decode or real tests were executed for this CLI release: Nix/GHC/Cabal are unavailable in the delivery environment.
- The uploaded archive includes a lock file; the original historical notes below predate that upload. Old logs and generated scripts were omitted to avoid presenting stale results as new.

---

# Validation status — Coxy Plutus Nix v0.2.0.0

**SOURCE MIGRATION CANDIDATE — LIVE COMPILATION REQUIRED.**

Previously observed on the user's machine in the standalone escrow project: GHC 9.6.7 / Plutus 1.72.0.0 compilation; 45 normal tests and 4 compiled-UPLC tests passed after correcting the CHaP cutoff, Nix license metadata, flag configuration, warning reporting, and Plinth.Plugin target version. The new project includes those fixes; it has not been rebuilt locally here.

Delivery checks performed in the artifact environment:

- PASS: 58 original Haskell source files inventoried with original SHA256 hashes; duplicate DatRed sources mapped to one canonical module; generated starter skeletons marked explicitly.
- PASS: 65 active Haskell files are registered by the Cabal component declarations and all referenced files exist.
- PASS: Explicit datum/redeemer constructor-index tables match original declaration order.
- PASS: Active source scan for legacy import/API names, obsolete QuickCheck calls, old plugin options and deferred compiler errors.
- PASS: GHC/Plutus pins, corrected CHaP cutoff, and UPLC target configuration inspected.
- PASS: `bash -n` for all shell scripts.
- PASS: Mocked compile/test runner control-flow checks (simulated build failure, simulated export failure, later targets continue, nonzero exit and diagnostic collection). These were shell control-flow tests only, not Haskell or Plutus execution.

Not performed here: Nix evaluation, Cabal solving, Haskell compilation, new Plinth compilation, real new-script decoding, migrated unit/property tests, new compiled-script execution, live network cost validation or Preprod transactions. Nix/GHC/Cabal are not installed in the artifact environment. The supplied compile/test scripts are intended to obtain these results on the user's existing working machine. No prebuilt scripts or invented flake.lock are bundled.
