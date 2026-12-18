# cardano-wallet-tools

Operator wallet-UTxO toolkit and a PureScript CIP-30 browser wallet,
built over one pure Haskell core. It owns the wallet-side concerns that
general transaction tooling leaves out — **trust-minimized UTxO
resolution**, **coin and collateral selection**, **consolidation /
collateral provisioning**, **balancing**, and **UTxO reporting** —
while delegating Conway transaction assembly to
[`cardano-tx-tools`](https://github.com/lambdasistemi/cardano-tx-tools).

## Why

A script-heavy transaction needs collateral equal to `fee × 150%`.
Most tooling pins collateral to a single wallet UTxO, so a wallet full
of small or token-bearing UTxOs fails to build even when it holds
ample funds. `cardano-wallet-tools` makes selection a first-class,
verifiable concern: multi-UTxO, native-asset-aware collateral with a
correct `collateral_return`, respecting `maxCollateralInputs`, with
honest shortfall reporting.

## Architecture

```
        wallet-core (pure, WASM-safe)
        selection · collateral · resolution verifier · reports
                 │                         │
        native operator CLI        Haskell → WASM
                                          │
                              PureScript CIP-30 browser wallet
```

- **N2C is trusted; Blockfrost/Koios are verified** — every third-party
  `TxOut` is backed by the producing transaction's CBOR with a checked
  `blake2b-256(body) == txid`. The verifier is pure, so the browser
  gets the same guarantee.
- **Build-only by default** — the core never holds keys. The browser
  signs via CIP-30; the CLI can optionally sign via an age vault.

See [`docs/design.md`](docs/design.md) and the project
[constitution](.specify/memory/constitution.md). The
[bundle](docs/bundle.md) file, version 1 or 2,, its checks and the submit planner are in the
`cardano-wallet-tools:ledger` sublibrary; the wallet commands (`cwt bundle
check`, `create`, `address`, `sign`, `submit`, `send`; see [wallet commands](docs/wallet.md))
and their runners are in `cardano-wallet-tools:wallet`. `cwt submit` and
`cwt send` read and submit through the Koios backend of haskell-lockness; a
host passes its own chain backend to the runner. `cwt send` pays ada and native
tokens from a vault or key file, after showing what leaves the wallet, or
writes a bundle for a key held elsewhere. `nix run .#devnet-acceptance` signs
and submits a bundle written by Singular on its development network, and pays
from a throwaway wallet with `cwt send`.

## Install

`cwt` is installed from a release, without building from source. See
[`docs/install.md`](docs/install.md) for the files of each release.

```bash
# macOS (Apple Silicon)
brew install lambdasistemi/tap/cwt

# Linux (x86_64): AppImage, DEB and RPM are on the release page
curl -L -O https://github.com/lambdasistemi/cardano-wallet-tools/releases/download/v<version>/cwt-<version>-x86_64-linux.AppImage
```

## FIDO2 vault

A signing key can be sealed to one or more FIDO2 authenticators instead of
a passphrase. The vault is a standard age file whose recipients are
`age1fido2-hmac1…` keys, wrapped by the `age-plugin-fido2-hmac` plugin:
the Nix app and `nix build .#cwt` include the plugin. For standalone
release binaries, install the plugin on `PATH`.

Run `age-plugin-fido2-hmac -g` for each authenticator. Choose **yes** to
require a PIN for decryption and **no** for a separate identity. Use the
printed `age1fido2-hmac1…` recipient and run
`age-plugin-fido2-hmac -m > identity.txt` to write the plugin's generic
identity. Enter the PIN at the terminal and touch the key when prompted.

```bash
# seal a key to two authenticators (repeat --recipient for each)
cwt vault create --fido2 \
  --recipient age1fido2-hmac1… --recipient age1fido2-hmac1… \
  --signing-key payment.skey --out payment.vault

# sign with whichever one is at hand; use the generic identity
cwt sign-tx --fido2-vault payment.vault --fido2-identity identity.txt \
  < tx.cbor.hex > signed.cbor.hex

# lost one? open with a surviving identity, seal to the new set
cwt vault rekey --vault payment.vault --fido2-identity identity.txt \
  --recipient age1fido2-hmac1… --recipient age1fido2-hmac1… \
  --out renewed.vault
```

The output file must not exist and is written with mode 0600. `rekey`
never changes the old vault. Stock `age -d -i identity.txt payment.vault`
opens the same file.

## Development

Everything runs inside the Nix dev shell:

```bash
nix develop
just build          # cabal build (-O0)
just unit           # run the test suite
just format-check   # fourmolu --mode check
just hlint          # hlint
just ci             # full local CI mirror
```

## Status

v0 scaffold: the pure `wallet-core` selection algorithms (collateral +
strategy). The `cardano-tx-tools`/ledger wiring, WASM target, operator
CLI, and PureScript CIP-30 wallet land as tracked follow-up tickets.

## License

Apache-2.0.
