# Modules model — 46

- `Cardano.Wallet.Tools.Ledger.SignBundle` keeps owning the signer's view; it
  gains the new sections. It may delegate to a new module
  `Cardano.Wallet.Tools.Ledger.SignView` for the section renderers (metadata,
  redeemer data, overlay naming) if `SignBundle` would otherwise exceed one
  responsibility. Dependency direction unchanged: ledger modules do not import
  wallet modules.
- Overlay naming reads `PackageOverlay` (cardano-ledger-rdf `Cardano.Tx.RuleSet`)
  triples; no new library dependency unless already in the package's
  build-depends.
- `Cardano.Wallet.Tools.Wallet.Command.Sign` unchanged except for what it
  prints, which it already takes from `signerView`.
- Tests: process-level in `test/Cardano/Wallet/Tools/Wallet/SignBundleSpec.hs`;
  pure-level in `test/Cardano/Wallet/Tools/Ledger/SignViewSpec.hs`.
