# Modules model (#29)

| module | sublibrary | responsibility | depends on |
|---|---|---|---|
| `Cardano.Wallet.Tools.Selection.Strategy` (changed) | core `lib` | token-aware selection over an abstract value, minimum and fee as functions; the lovelace-only path folded in | base, containers |
| `Cardano.Wallet.Tools.Ledger.Payment` (new) | `ledger` | ledger values for selection: provider outputs and parameters to ledger types, minimum ada, fee fixpoint, the unsigned Conway body, the payment summary | core selection, cardano-ledger-api |
| `Cardano.Wallet.Tools.Wallet.Command.Send` (new) | `wallet` | the `send` command: reads through `ChainBackend`, network agreement, summary and confirmation, then sign-and-submit or bundle | ledger `Payment`, existing `Sign`, `Submit`, `Bundle`, `Settings` |
| `Cardano.Wallet.Tools.Wallet` (changed) | `wallet` | registers `send` in the tree and the exit table | `Command.Send` |

Dependency direction stays core ← ledger ← wallet. Data in
[data-model.md](data-model.md), signatures in
[functions-model.md](functions-model.md). Module placement inside a
sublibrary is the commit owner's call if a split reads better; the
direction is not.
