# Data model — 46

No persisted data changes: bundle JSON, rule set package, `Bundle`,
`Resolution` unchanged.

- Overlay names: a map from an identifier's kind (`PaymentKey`,
  `PaymentScript`, …) and bytes to the label of the entity declaring it.
  Invariant: keyed on kind and bytes, never on the identifier node's name.
- Metadata display value: text, integer, bytes, list or map; a list whose
  items are all text displays as one joined text with its item count.
- New fixtures: `test/fixtures/` copy of the treasury bundle and the
  internal-movement package, with provenance; the golden view text.
