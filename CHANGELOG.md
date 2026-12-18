# Changelog

## [1.2.8](https://github.com/wimsio/plutus-nix/compare/v1.2.7...v1.2.8) - 2026-12-18

### 🚀 Overview

The new [`cli/` workspace](https://github.com/wimsio/plutus-nix/tree/v1.2.8/cli) uses **GHC 9.6.7** and **Plutus 1.72.0.0**. Developers can build individual contracts or run the full build and test suites from the same Nix environment.

### ✨ Added

- Added an automated CLI for environment checks, contract compilation, test execution and build diagnostics.
- Included 16 targets covering escrow, milestones, disputes, vesting, voting, auctions, automated market making and teaching examples. The starter target covers decoding only.
- Added seven test suites covering escrow, vesting and teaching examples, including an escrow suite that runs compiled UPLC.

### 🔧 Changed

- Pinned the Nix compiler to `ghc967`, the Plutus dependencies to `1.72.0.0` and the Hackage and CHaP package index dates.
- Migrated legacy ledger imports to `PlutusLedgerApi` and updated validator wrappers to use `BuiltinUnit` and `check`.
- Replaced `unstableMakeIsData` with explicit `makeIsDataIndexed` mappings that preserve constructor order.

### 🧭 Upgrading from v1.2.7

Run the following commands from the repository root with Nix installed.

```bash
cd cli
nix develop
ghc --version
cabal update
cabal build all
cabal test all
```

The compiler plugin is `Plinth.Plugin`. Scripts still target **Plutus V2** and **UPLC 1.0.0**. The names `EscrowV2` and `EscrowV3` identify revisions of the escrow application.

See the [migration notes](https://github.com/wimsio/plutus-nix/blob/v1.2.8/cli/docs/MIGRATION.md) and [automated CLI guide](https://github.com/wimsio/plutus-nix/blob/v1.2.8/cli/docs/AUTOMATED-CLI.md) for details.

### 👥 Contributors

- **Bernard Sibanda** — GHC 9.6.7 workspace migration and release preparation.

## [1.0.1] - 2025-10-20

### 🚀 Overview
This release refines the Plutus vesting validator logic, improves cross-version compatibility, and enhances off-chain utility integration for smoother testing and serialization.  

**Contributors:** Bernard Sibanda  

### ✨ Added
- Integrated **advanced security checks** in `mkVestingValidator`:
  - Beneficiary signature verification  
  - Deadline and validity window limits  
  - Code integrity matching to prevent double spend  
  - Output address consistency and datum type safety  
- Added `Utilities.hs` module for:
  - `wrapValidator`, `writeValidatorToFile`, and `validatorAddressBech32`
  - `posixTimeFromIso8601` for ISO 8601 → POSIX conversion  
  - `printDataToJSON` for readable datum output  
- Introduced support for **Bech32 address export** and **local validator file generation**

### 🧩 Fixed
- Compatibility with `plutus-ledger-api-1.0.0.1` (removed V3+ API dependencies)
- Missing imports for:
  - `Prelude (Show, Integer, IO, String, fromJust)`
  - `Data.Maybe (fromJust)`
  - `PlutusTx.Prelude (mempty, (+))`
  - `Cardano.Api (NetworkId(..), NetworkMagic(..))`
- Corrected `traceIfFalse` string type errors by enabling `OverloadedStrings`
- Fixed `fromBuiltinData`, `txOutDatumHash`, and `findDatum` scope errors

### 🔧 Changed
- Simplified validity window checks (`interval` and `contains`)
- Reverted to V2 context-style validator for stability
- Consolidated helper utilities under one consistent import path
- Improved documentation and indentation throughout validator code

### 👥 Contributors
- **Bernard Sibanda** — core validator refactor, utility integration, and release preparation