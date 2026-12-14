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
