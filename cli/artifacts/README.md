# Generated test artifacts

No compiled contracts are bundled. `scripts/compile-all.sh` creates a fresh run directory. Each exported script has a matching `.plutus`, `.cbor.hex`, `.script-hash.hex`; the exporter checks PV10 and PV11 decode. These are test-only files, not audited, and parameterized examples use synthetic inputs. The incomplete starter validator is only decoded; the runner deliberately emits no script file for it. Keep legacy deployed contracts separate.
