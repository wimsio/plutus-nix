# Coxy Lucid Evolution portable source kit (experimental)

This Node.js source kit uses the pinned `@lucid-evolution/lucid` 0.4.29 SDK. It contains the public visual plan, compiled script, a recursive Data codec, snapshot-scoped provider, and native unsigned transaction constructor. It contains no session token, separate runtime variable values or wallet credentials. Plan literals may contain public values supplied by the developer.

## Native check

Use Node.js 20+ and npm. In the extracted kit directory, run `npm install --ignore-scripts --no-audit --no-fund` (network access required), then `npm run check`. Retain the generated package-lock.json; subsequent installations can use `npm ci --ignore-scripts --no-audit --no-fund`. This is an import and serialization check, not a blockchain test. The SDK was not installed or executed in the release packaging environment.

## Build

In the original Studio, select Lucid, make and review a live transaction plan, build it, and explicitly download the reviewed public snapshot. Review the snapshot's public UTxOs and protocol parameters, keep it local, and do not reuse a stale snapshot. The snapshot is separate from this source kit. With the snapshot file in the kit directory, run:

```bash
node worker.mjs build lucid-snapshot.json unsigned-result.json
```

The output contains full unsigned transaction CBOR and a transaction ID. The worker uses a snapshot provider and performs no live network queries, signing or submission. The Studio applies additional independent CBOR and live-input checks; the portable worker alone does not apply those Studio checks. Never sign a transaction from an outdated or unreviewed snapshot. The output is not a Cardano CLI `tx.body` file. Use a compatible external signer only after reviewing the full transaction; Coxy Wallet signing integration is a later milestone.

`studio-client.mjs` contains the plan and calls the existing authenticated same-origin Studio API to obtain a fresh live preview and build with native Lucid. Use it only with the local Studio and a CoxyAPI-compatible client. It does not expose the Studio API over the internet. A hosted application needs its own audited, explicitly configured provider and wallet adapter, including live UTxO and protocol parameter reads, transaction review and authorization. No remote provider or hosted signer is shipped.

Runtime scope: Preprod/Preview, Plutus V1–V3, one spending script input or one mint policy, inline datums with verifiable hash, reviewed fee payer inputs and a separate pure-ADA collateral input. Reference-script publication and unsupported datum/reference queries remain on Cardano CLI. No staking/governance, multi-validator, global NFT/datum index or automatic submission.
