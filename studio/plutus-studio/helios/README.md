# Helios unsigned runtime
Node.js 20+, npm ci --ignore-scripts --no-audit --no-fund.
Use worker.mjs check for SDK import/codec; worker.mjs build SNAPSHOT RESULT for a public reviewed snapshot.
Studio independently verifies returned CBOR and rechecks local node state before releasing it. Running the worker alone bypasses those server checks.
Only Preprod/Preview; no wallet keys, signing, or submission. Use Studio for live review.
