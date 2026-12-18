# Provenance of the rule fixtures

From lambdasistemi/cardano-ledger-rdf at commit
`1067e6cc8cf844572e9712b0d7a2b0b6c707f732` (Apache-2.0):

- `unsupported/nested-constraint.shacl.ttl` is
  `tx-rdf-rules/test/corpus/refusals/sh-property.shacl.ttl`, unchanged,
  renamed so that its name does not repeat the construct it holds.
- `shapes/payment-minimum.shacl.ttl` is adapted from
  `tx-rdf-rules/test/corpus/shapes/payment-minimum.shacl.ttl`: every
  output, not one recipient's, and a violation rather than a warning.

Written for this repository: the notices, the destination rule, the
overlay and the blueprints (their schema shapes follow the CIP-57 subset
`tx-rdf-core` reads).

Also from lambdasistemi/cardano-ledger-rdf at commit
`1067e6cc8cf844572e9712b0d7a2b0b6c707f732`, byte for byte (Apache-2.0):

- `shapes/self-swap.shacl.ttl` is
  `docs/case-studies/2026-05-amaru-treasury/shapes/self-swap.shacl.ttl`.
- `blueprints/sundae-order-typed.cip57.json` is
  `docs/case-studies/2026-05-amaru-treasury/blueprints/sundae-order-typed.cip57.json`.

Written for this repository, run by the devnet acceptance
(`devnet/acceptance.sh`) and by nothing else: `devnet/input-ceiling` and
`devnet/input-ceiling-conforming`, two rule sets over the resolved value of
the spending inputs, joined through the producer of each input.
