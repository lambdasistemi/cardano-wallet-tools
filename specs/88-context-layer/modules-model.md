# Modules — 88 (new or changed)

- `Wallet.Context` (new; may be split under that name) — the layer as data:
  its format, its reading, its state against a committed identity and a
  baseline, and which package a run applies. Decisions are pure, over a tree
  already read. Knows no command and prints nothing.
- `Wallet.Context.Store` (new) — the writes: a file renamed into place, the
  baseline, the one line of the configuration file.
- `Wallet.Command.Context` (new) — the five commands: settings, messages.
- `Wallet.Settings` — the settings `context`, `context-identity` and the
  wider meaning of `rules`.
- `Wallet.RulePackage` — loads the package that was selected. `sign` and
  `bundle check` go through one function for layer, selection and own keys, so
  the two cannot differ.
- `Wallet.Command.Sign`, `Wallet.Command.BundleCheck` — call it first.
- `Ledger.LocalOverlay` — joins more than one overlay, and the check of the
  opened key against `self.ttl`.
- `Ledger.SignBundle` — prints the context line it is given.
