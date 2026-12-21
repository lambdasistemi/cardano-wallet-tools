# Provenance of the local overlay fixtures

- `registry-package-overlay.ttl` is `rules/fixtures/signer/sweep.overlay.ttl`
  of lambdasistemi/cardano-keri at commit
  `d06b1fa3c72329e77bbcafe39664fc3104418a6d`, byte for byte: the overlay of
  a registry in the layout `ckeri registry overlay --payer` writes (the
  renderer `renderOverlay` of
  `offchain/registry-commands/Cardano/KERI/Deployment/Registry/Command/Overlay.hs`).
  It fixes the names a rule set package of that repository matches: the
  entity label `signer.payer`, an entity labelled with the whole address
  text, both over an identifier of leaf type `PaymentKey`. The specs read
  the labels and the identifier form from it, and require the overlay that
  `cwt local-overlay` writes to use the same.
- `package-overlay.ttl` is written for this repository: the overlay of a
  package that names the application script and no payer, in the same
  layout, so that the payer can only come from the signer's local overlay.
