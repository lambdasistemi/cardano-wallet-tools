# Data — 43

No new or changed data. `Bundle`, `BundleRefusal` and the bundle JSON are
unchanged. The `signers` field now admits every bech32 spelling of a Cardano
address the ledger decodes (base, enterprise, pointer), regardless of length;
checksum and address decoding still refuse as `BundleField "signers"`.
