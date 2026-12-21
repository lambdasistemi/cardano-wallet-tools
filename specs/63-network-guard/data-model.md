# Data — 63

## BundleRefusal: two new cases

- **transaction address on another network** — carries the declared
  magic, the transaction identity, the position of the address in that
  transaction (output index, collateral return, withdrawal, resolved
  input with its reference and position, or the body's network field),
  and the address as bech32 (or as the body field's value).
- **signer address on another network** — carries the declared magic
  and the signer address as written in the bundle.

Invariants:

- A case is produced only when the address's network kind differs from
  `networkOfMagic` of the declared magic.
- The rendering names the declared magic, its kind (mainnet or a test
  network), the address and its kind, and the limit (address headers
  tell mainnet from test only).
- Order in `bundleRefusals`: after the existing structural checks of a
  decodable transaction; a transaction whose envelope does not decode
  is judged by neither case.

No change to the bundle JSON format, the witness format or the receipt.
