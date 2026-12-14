# Functions model (#27)

New or changed signatures only. Names are the contract; exact type
spellings may follow `opt-env-conf`'s.

| function | arguments | result | notes |
|---|---|---|---|
| `defaultWalletMount` | — | `WalletMount` | `cwt`'s mount: `CWT_` prefix, cwt config file |
| `walletParser` | `mount :: WalletMount` | `Parser WalletCommand` | the whole tree; a host mounts it with `command "wallet" … (walletParser mount)` |
| `runWallet` | `backend :: SubmitBackend` (slice 3), `command :: WalletCommand` | `IO ExitCode` | performs the command; never calls `exitWith` itself |
| `walletDocs` | `prefix :: String` (e.g. `"cwt"`, `"singular wallet"`) | `Text` (Markdown) | the documentation page rendered from the tree |
| `renderIdentity` | `identity :: Identity` | `String` | the `--version` line and first help line |
| `cwt` `main` | — | `IO ()` | identity, `walletParser defaultWalletMount` at top level, `runWallet`, usage errors exit 2 |
| `wallet-host-example` `main` | — | `IO ()` | `wallet` subcommand = the tree, plus one unrelated command |

## Slice 2 rows

| function | arguments | result | notes |
|---|---|---|---|
| `walletParser` | unchanged | `Parser WalletCommand` | gains `create`, `address`, `sign BUNDLE` |
| `enterpriseAddress` | `magic :: Word32`, verification key | `Text` (bech32) | header 0x60 test or 0x61 main, blake2b-224 of the key; in the ledger sublibrary, or the core library if it is already used there |
| `signerView` | `Bundle` | `[Text]` (stderr lines) | outputs and fee from each decoded body, then the effects labelled as the builder's claims |
| `signBundle` | signing key, `Bundle`, output directory | `IO (Either SignRefusal [FilePath])` | signer membership, magic check, free paths, then exclusive writes through `detachedWitness` and `witnessEnvelope` |
| `passphraseSourceFor` | `magic :: Word32`, descriptor, variable | `Either PassphraseRefusal PassphraseSource` | Singular's rule: the descriptor wins; the variable is refused on public networks and when empty |

## Slice 3 rows

| function | arguments | result | notes |
|---|---|---|---|
| `koiosChainBackend` | provider settings | `IO ChainBackend` | haskell-lockness Koios provider and `koiosSubmitter`; `cwt`'s backend |
| `runWallet` | `backend :: ChainBackend`, `command :: WalletCommand` | `IO ExitCode` | the backend argument arrives in this slice; offline commands never call it |
| `submitBundle` | backend, `Bundle` and its bytes, witnesses | `IO (Receipt, ExitCode)` | network agreement, pairing, all checks, then ordered send with confirmation; rerun skips included transactions |
