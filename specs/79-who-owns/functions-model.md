# Functions — 79 (new or changed, exported)

- `signerView` keeps its type; its first argument is now the package as
  loaded, not one with the own keys file joined and marked.
- `Names`: built from `Maybe RuleSetPackage`, `Maybe LocalOverlay` and the
  bundle's signers (`NonEmpty Text`), once for a view.
- One function gives the text of the name of an identifier; the forms for an
  address, a stake account, a key hash and a credential are over it.
- `signerPlaces :: NonEmpty Text -> ByteString -> [Int]` in `Bundle` — the
  places of a payment key hash in the signer list.
