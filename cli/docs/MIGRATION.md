# Migration notes and known limitations

## API changes

- Legacy `Plutus.V*.Ledger.*` imports map to `PlutusLedgerApi.V*` modules. `ValidatorHash` types become `ScriptHash` (datum field names are unchanged). `PlutusTx.Builtins.Class` is replaced with modern `PlutusTx.Builtins`. Removed old serialized `Script`, `Validator` and `MintingPolicy` wrappers; the compatibility names in `Coxy.Script` alias `SerialisedScript` only. Source wrappers return `BuiltinUnit` via `check`. Parameter application uses `unsafeApplyCode` and `liftCode plcVersion100`, matching the compiler target. No deferred errors.
- Original `unstableMakeIsData` declarations were changed to explicit `makeIsDataIndexed` tables preserving declaration order. Unneeded datum/redeemer `makeLift` splices were removed in the unparameterized escrow revisions and split types; original parameter Lift splices remain where required. The typed validator logic and field ordering are preserved except for the explicit corrections below. `Escrow` uses the user's accepted source port, with the original export alias restored.
- Shared helper uses the official `serialiseCompiledCode`, `deserialiseScript`, and `hashScript` APIs. No old `cardano-api`, old ledger or emulator dependency. The `Utilities` module provides local compatibility for JSON data, script hashes and addresses; `tryReadAddress` handles Shelley base and enterprise payment addresses and rejects unsupported pointer/Byron/reward addresses rather than guessing. Off-chain `CGTime` still uses seconds; conversion helpers to ledger POSIXTime use milliseconds.
- A shared narrow Nix metadata exception handles the upstream `prettyprinter-configurable` Cabal omission; no global unfree override. User must reuse their actual tested lock; this package contains no fabricated lock. Source: https://github.com/IntersectMBO/plutus/blob/fb828939f24894174a5144cd62134ec26/prettyprinter-configurable/LICENSE .
- `Plinth.Plugin` and default target version reference: https://github.com/IntersectMBO/plutus/blob/1.72.0.0/plutus-tx-plugin/src/PlutusTx/Options.hs . Ledger language/version gating: https://github.com/IntersectMBO/plutus/blob/1.72.0.0/plutus-ledger-api/src/PlutusLedgerApi/Common/Versions.hs . Official template base: https://github.com/IntersectMBO/plinth-template/tree/c8dfafc4d2e25ad7da4a8775cb4427c3ef37b93f/template .

## Explicit behavior corrections (require retest)

- Escrow V2/V3 and split contracts: `assertNoContinuingOutput` now returns Bool, and callers consume it explicitly. This follows the correction already tested for the original escrow, avoiding discarded unit checks. Existing trace messages and datum/action constructors remain.
- Universal: `MintAmount` was an unconditional `True` stub. It now checks the actual minted value against the existing comparator. The legacy `paramsFromCode` placeholder remains a failing unused API; the wrappers now consume their lifted parameters directly. Empty rule sets and `Pass` are still possible, so never expose unchecked arbitrary rule configurations.
- AMM: duplicate tuple Eq instance removed in favor of the upstream instance. The previously lazy, discarded NFT and positive swap amount checks are now actual Boolean guards. Existing `onlyPoolAssets` predicate now checks both pool input/output. These are explicit corrections, not a completed AMM audit.
- Voting: modern `check` wrapper replaces handwritten Haskell unit return. Auction local Value lookup/payment aggregation use current ledger helpers; equivalent intended aggregation, not a redesign. Examples now use synthetic 28-byte hashes rather than invalid sample policy/key lengths.

## Known original limitations; do not deploy these examples

| Contract | Original limitation to resolve in a later audited release |
|---|---|
| Vesting | `codeMatches` and `datumTypeSafe` are unconditional True placeholders. Review cancel payout and validity windows. |
| Auction | The bid logic derives a bidder key from the continuing script output, normally a script credential. Real auction bid flow needs redesign and UPLC tests. |
| AMM | Original reserve calculations do not fully tie all datum reserves to actual values and LP supply/fair redemption; no independent proof of proportional fairness, mint uniqueness, or slippage. Do not use as a DEX. |
| Universal | `Pass`/empty rule sets can permit spending. `paramsFromCode` is a placeholder. Restrict rule configuration and perform adversarial evaluation. |
| DatRed | `Compare` intentionally validates only datum/redeemer equality; not ownership-protected. Educational demo. |
| Generated starter | Every original constraint returns True. Compiles and decodes only; no export in the runner. Preserved skeleton tests are not meaningful assertions. |
| Voting, escrow variants and split validators | Compile/test migration is not independent security verification. Review authorization, token uniqueness, batching, value conservation, cross-script binding and deadlines. |

The .plutus files emitted by the normal exporters are test-only. Keep original deployed scripts and hashes separate. Neither this lab nor the previously passed escrow test suite is proof of safe mainnet use.

## Consolidation after user testing

Use the user's exact working flake.lock and resolved Cabal dependency freeze, record all successful component builds and hashes, correct each compiler/test error, add per-validator CEK tests and Preprod live transaction acceptance. Migrate ledger V3 independently once V2 baseline is stable. Do not widen the compiler target automatically.
