# Modules — 83 (new or changed)

- `Vault.Scrypt`, `Vault.File` — judge a vault's bytes without a passphrase,
  and tell the ways of opening apart. The only place that reads the age
  library's errors.
- `Vault.Passphrase`, `Wallet.Passphrase` — the opening prompt is given by the
  caller; today's text stays the default.
- `Wallet.Signer` — reading a signer apart from unlocking it. `Cli.Vault`
  (`sign-tx`) gives the same refusals by the same functions.
- `Wallet.BeforeSigning` (new) — pure: which record is a vault's, the block and
  the prompt, from facts already established. Depends on `Ledger.Names`,
  `Ledger.Rules`, `Ledger.NetworkTime` and `Wallet.Context.Format`.
- `Wallet.RulePackage` — hands on the vault records of the layer in use.
- `Wallet.Context` — the one function that makes a recorded path, used by
  `context vault` and by `sign`.
- `Ledger.NetworkTime` — the short name of a network, beside the long one.
- `Ledger.SignBundle` — wording of the signer refusal; the view is unchanged.
- `Wallet.Command.Sign` — the order.
