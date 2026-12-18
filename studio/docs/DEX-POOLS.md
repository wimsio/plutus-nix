# Coxy Plutus DEX research extension v0.4.0

Target: existing coxy-plutus-nix 0.2.0.0, GHC 9.6.7, Plutus 1.72.0.0, Plutus V2 / UPLC 1.0.0. The package version is left unchanged to preserve existing component relationships. No dependency or lock-file changes. New code uses the module-local Plinth pragmas from hotfix v0.3.3.

## Scope and source mapping

The two supplied archives were inspected as architectural references, not bundled or translated line-by-line. StableSwap NG `README.md`, `contracts/main/CurveStableSwapNGMath.vy`, and `contracts/main/CurveStableSwapNG.vy` describe amplified stable exchange and liquidity operations. The independent two-asset equation here uses a single integer coefficient C (not the upstream A parameter convention), normalized asset units and an integer witness. StableSwap NG's general N-coin Newton methods, factory, gauges, metapools, oracles, rate/rebase and ERC4626 support are not ported.

Uniswap `v4-core-main/README.md`, `src/PoolManager.sol`, `src/libraries/Pool.sol`, `src/libraries/Hooks.sol`, `src/libraries/LPFeeLibrary.sol` describe singleton pools, transient delta settlement, ticks, fee overrides and lifecycle hooks. The new range-style pool is a virtual-reserve constant-product pool with explicit price bounds and a fixed or signer-authorized bounded fee. It does NOT implement exact v4 sqrt-price/tick math, multi-position liquidity, flash accounting, arbitrary callbacks, ERC6909 claims, or multi-hop routing. It is not a drop-in port of v4.

Licensing: the supplied Curve LICENSE reserves reproduction/distribution rights except where specific source headers provide otherwise. Uniswap's `licenses/BUSL_LICENSE` names non-production use and a change date of the earlier of 2027-06-15 or a date specified in its license domain; certain individual files have MIT headers. The original archives, code and trademarks are not redistributed. The new Haskell implementations are independently expressed research prototypes based on mathematical and architectural concepts, not a claim of licensing clearance. Review applicable rights before distribution or production use.

## Install and test

From your working project root, run `python3 /path/to/extension/install.py . --dry-run`, then `python3 /path/to/extension/install.py .`. The installer appends Cabal component definitions and CLI matrices, copies only new files, backs up modified files, refuses to overwrite conflicting local files, and is idempotent. It does not run builds, make network calls, read credentials, or alter existing validators.

```sh
cabal build lib:dex-pools -j2
cabal build exe:compile-stableswap exe:compile-v4-pool -j2
cabal test dex-pool-tests dex-uplc-tests --test-show-details=direct -j2
cabal run exe:compile-stableswap -- artifacts/stableswap-demo
cabal run exe:compile-v4-pool -- artifacts/v4-pool-demo
cabal build all -j2
cabal test all --test-show-details=direct -j2
```

The CLI matrix now includes `stableswap`, `v4-pool`, `dex-pool-tests` and `dex-uplc-tests`. If installed, `./plutus all --skip-update --jobs 2` includes them. Original `scripts/compile-all.sh` and `scripts/test-all.sh` also read the updated lists. Existing 16 contract targets and seven test suites remain.

## State and transaction model

Both pools share `DexPool` with an immutable configuration: two distinct **native tokens (not ADA)**, a unique state NFT, owner payment key hash, curve and fee rule. ADA for minimum UTxO is held separately and preserved during state transitions. The actual input/output values, not a cached reserve datum, determine reserves. The inline datum is `PoolState nonce`, starting at 0 and incrementing on each successful swap or fund. The one-shot mint policy requires a specific seed TxOutRef to be spent, owner signature and exactly one state token in the entire mint field. It is separate from the validator to avoid circular script hashes. The owner must initialize the NFT at the intended script with correct reserves and inline datum. The policy does not enforce placement; it cannot burn or re-mint. An owner who closes can reuse the existing NFT; this is not an immutable registry or proof of initial pool authenticity.

`Swap trader direction grossIn minOut actualOut feeBps witness expiry` requires trader signature, expiry, bounded fee, positive slippage bound, exact reserve transition, unchanged ADA deposit, unique continuing output and nonce, no minting, no other spending scripts or unrelated wallet inputs/outputs, and exact net input/output assets paid by/to the trader. `direction=True` means A in/B out. The signer-authorized fee variant requires an additional trusted signer; it is not an executable hook. No outside oracle or executable callback is called. `Fund dx dy` is owner-only and increases reserves. `Close` is owner-only and returns the pool value including NFT to the owner with no continuing output. Owners fund network fees separately. No public LP shares are issued; the owner can withdraw all liquidity. Never treat this prototype as decentralized pooled custody. Ledger-valid transaction assembly, collateral, min UTxO, fees, and real balancing remain off-chain responsibilities.

### Stable invariant

For normalized `x = rawA * scaleA * 10^6`, `y = rawB * scaleB * 10^6`, positive `C` (amplification), define:

`F(d) = 4*x*y*(C*(x+y)-(C-1)*d)-d^3`.

There is a unique positive root since the residual is strictly decreasing for positive d. Off-chain binary search returns `d = ceil(root)`. The validator checks `F_old(d-1)>0`, `F_old(d)<=0`, then `F_effective(d)>=0`. Effective input uses `floor(gross*(10000-fee)/10000)`; fee remainder stays in the actual pool. This is conservative and may reject dust trades because of integer rounding. `C` in [1,10000], scale in [1,1000000], each raw reserve in [1,10^15]. Multipliers are fixed units, not price oracles. The curve does not guarantee a fiat peg.

### Range-style invariant

For immutable positive virtual reserves `va`, `vb`, check `(effectiveA+va)*(effectiveB+vb) >= (oldA+va)*(oldB+vb)`. The marginal curve-price proxy is `(reserveB+vb)/(reserveA+va)`; enforce configured lower and upper price in millionths of B/A on actual old and new reserves. This is a bounded virtual-reserve curve, not Uniswap tick-based positions or exact concentrated liquidity. Fee retention changes the product. Witness is zero. Price bounds are not external market prices.

## Quote locally

```sh
python3 scripts/dex-quote.py stable --x 1000000 --y 1000000 --amount 10000 --fee 4
python3 scripts/dex-quote.py range --x 1000000 --y 1000000 --amount 10000 --fee 30
```

Quote helper only does arithmetic. It does not fetch live state or construct/sign transactions. Set minimum output according to your slippage tolerance and use a recent pool UTxO. The Haskell `DexMath.quoteExactIn` and `invariantWitness` are also available to an off-chain builder. Redeemer encoding uses `makeIsDataIndexed`: Swap=0, Fund=1, Close=2; fields in source order. Obtain canonical Plutus data with `PlutusTx.toData` rather than assuming encoding of ledger newtypes.

## Export a concrete testnet pool

The no-argument exporter and single-directory exporter use deliberately fake identifiers and are for decode/smoke checks only. To export concrete scripts, supply public chain identifiers. No signing secrets are accepted. Use real testnet UTxO and token IDs in your own environment. Both token policies must already exist, be native non-ADA tokens, and be distinct as asset classes. The seed must be a spendable UTxO controlled by the owner. Empty token name is supplied as `''`. Use raw token-name hex, not a CIP-14 fingerprint. `OWNER` is the 56-hex payment verification key hash, not an address.

```sh
# Set the following shell variables yourself to public identifiers:
# SEED_TXID (64 hex), SEED_INDEX, OWNER (56 hex), A_CS/A_TN, B_CS/B_TN.
cabal run exe:compile-stableswap -- --params artifacts/stable-testnet \
  "$SEED_TXID" "$SEED_INDEX" "$OWNER" "$A_CS" "$A_TN" "$B_CS" "$B_TN" \
  100 1 1 4
# Parameters: coefficient, scale A, scale B, fixed fee bps.

# Use a DIFFERENT seed UTxO for the range pool.
cabal run exe:compile-v4-pool -- --params artifacts/range-testnet \
  "$SEED_TXID" "$SEED_INDEX" "$OWNER" "$A_CS" "$A_TN" "$B_CS" "$B_TN" \
  10000000 10000000 500000 2000000 fixed 30
# Alternatively use: authorized "$HOOK_PAYMENT_KEY_HASH" 1 100
```

Each exporter emits a state NFT policy, pool validator, CBOR hex, script hash hex, initial datum JSON, and mint redeemer JSON. Script hashes use the project's existing Coxy.Script utility. No transactions are submitted. Exports are labeled DEMO or TESTNET and the project envelope explicitly says test only. Before funding use an independent Cardano CLI hash comparison and ledger integration test.

## Tests and remaining work

`dex-pool-tests`: pure integer math/property checks, both directions, signer and fee authorization, time, slippage, replay-like nonce errors, no minting, output collision, payout checks, owner funding/close and one-shot mint checks. `dex-uplc-tests`: serialized scripts evaluated against the existing upstream PV10 **test fixture** with positive and negative cases; test model budgets are not network estimates. Neither suite has been executed in the packaging environment because GHC/Nix/Cabal are unavailable. The Python reference model and installer have separate local checks. Compilation, execution budget, transaction validity, state NFT lifecycle, concurrent swap behavior, asset precision, and adversarial integration tests must pass before even limited testnet use. No security audit or production certification is claimed.

Future milestones: authenticated factory and initialization proof, fungible LP share policy and proportional withdrawal with supply accounting, genuine tick-based multi-position ranges, reference-script hooks, collision-safe multi-pool settlement, fee governance and real node testnet transaction builder. Do not add public liquidity to the owner-funded prototype.
