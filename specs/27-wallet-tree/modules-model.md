# Modules model (#27)

New public sublibrary `wallet` of package `cardano-wallet-tools`
(`visibility: public`, consumed as `cardano-wallet-tools:wallet`), source
dir `wallet/`. Depends on the core library, `cardano-wallet-tools:ledger`
and `opt-env-conf`. The core `library` stanza gains no dependency.

Dependency direction:
`app/Main (cwt)` → `Wallet` → `Wallet.Command.*` → core `Vault.*`,
`Sign.*` and `Ledger.*`; `Wallet.Docs` → `Wallet`;
`wallet-host-example` → `Wallet` only. Nothing below `Wallet` imports
`opt-env-conf` except `Wallet` and `Wallet.Command.*`.

| module | responsibility |
|---|---|
| `Cardano.Wallet.Tools.Wallet` | the tree: the mount parameter, the wallet command parser (every command and setting declared once), the runner returning an exit status, the submit backend record (slice 3) |
| `Cardano.Wallet.Tools.Wallet.Command.*` | one module per command: its settings and its effectful run, reusing the existing vault, sign and ledger functions |
| `Cardano.Wallet.Tools.Wallet.Docs` | the wallet documentation page rendered from the tree for an invocation prefix |
| `Cardano.Wallet.Tools.Wallet.Identity` (or in `app/`) | the program identity line from version and commit |
| `app/Main.hs` (`cwt`) | identity + tree at top level + default mount + `cwt`'s submit backend (slice 3); no command or setting of its own |
| `wallet-host-example/Main.hs` | executable mounting the tree under `wallet` beside one unrelated command; test program only |

Removed: `Cardano.Wallet.Tools.Cli.Vault` and
`Cardano.Wallet.Tools.Ledger.Cli.Bundle` lose their
`optparse-applicative` parsers (their runners move into
`Wallet.Command.*` or stay as plain functions the tree calls); `app/Cli/*`
go away if nothing else uses them. `optparse-applicative` leaves every
stanza that no longer imports it.

Tests: new specs under `test/Cardano/Wallet/Tools/Wallet/` (module paths
`Cardano.Wallet.Tools.Wallet.*Spec`, selectable with
`--match "Cardano.Wallet.Tools.Wallet"`); existing command-line specs keep
their module paths and are moved to the new verb names. Snapshots under
`test/fixtures/help/`.

Data rows: `data-model.md`. Signatures: `functions-model.md`.
