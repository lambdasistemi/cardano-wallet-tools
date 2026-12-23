# Modules — 81 (new or changed)

- `Ledger.Amount` (new) — how a person reads an amount: ADA from lovelace,
  signed and unsigned, and grouped raw quantities. Depends on nothing here.
- `Ledger.NetworkTime` (new) — the name of a network magic and the UTC time of
  a slot on the public networks. Takes the mainnet magic from
  `Ledger.Address`.
- `Ledger.NetFlow` (new) — who loses and gains what in one transaction, as
  data, from the body and the resolved outputs, and whether it balances.
  Knows no overlay and renders nothing.
- `Ledger.SignView` — renders the flow, the validity lines and amounts. Owns
  the overlay lookup, as before; `NetFlow` never imports it.
- `Ledger.SignBundle` — orders the first lines.
- `Ledger.Rules` — the amount in the Byron input line only.
- `Wallet.Command.Sign` — writes the view as UTF-8.
