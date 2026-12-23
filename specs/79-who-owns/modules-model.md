# Modules — 79 (new or changed)

- `Ledger.Names` (new) — who an identifier is and who says so: reads the
  labels of the package's overlay and of the own keys file, keeps which file
  each came from, knows the places of the bundle's signers, and is the only
  place that spells a name or a mark. Takes over the names part of
  `Ledger.SignView`. Depends on `Rules` (the terminal-safe filter),
  `LocalOverlay`, `Bundle`; nothing of it depends on `SignView`.
- `Ledger.SignView` — asks `Names` for every name; holds no lookup. The line
  of an input at a Byron address is spelled here or through the same
  rendering, and no longer apart in `Ledger.Rules`.
- `Ledger.SignBundle` — builds the names once for a bundle, writes the names
  line and the signer list, and gives the asset-flow rows the overlay marked
  `[local]` that they have today.
- `Ledger.LocalOverlay` — gives its statements to `Names`; nothing else changes.
- `Ledger.Bundle` — the places a key has in the signer list, beside the key
  hashes it already gives.
- `Wallet.Command.Sign` — passes the package and the own keys file as read;
  says the entry of the opened key.
- `Ledger.NetFlow` — unchanged: it knows no name.
