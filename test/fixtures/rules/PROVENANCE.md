# Provenance of the rule fixtures

Every directory under `packages/` and `devnet/` is a version 1 rule set
package, as specified in `docs/rule-set-package.md` of
lambdasistemi/cardano-ledger-rdf. The unit suite loads every one of them
with the library's loader and requires their examples to hold; the
manifests and the example transactions are written for this repository
(the example transactions are built with the ledger by the test support,
and stored as CBOR hex).

From lambdasistemi/cardano-ledger-rdf at commit
`1067e6cc8cf844572e9712b0d7a2b0b6c707f732` (Apache-2.0):

- `unsupported/nested-constraint.shacl.ttl` is
  `tx-rdf-rules/test/corpus/refusals/sh-property.shacl.ttl`, unchanged,
  renamed so that its name does not repeat the construct it holds. It is
  no package: it is the rule file the loader must refuse.
- `packages/payment-minimum/rules/payment-minimum.shacl.ttl` is adapted
  from `tx-rdf-rules/test/corpus/shapes/payment-minimum.shacl.ttl`: every
  output, not one recipient's, and a violation rather than a warning.
  `packages/blueprints/rules/payment-minimum.shacl.ttl` is a copy of it.
- `packages/self-swap/blueprints/sundae-order-typed.cip57.json` is
  `docs/case-studies/2026-05-amaru-treasury/blueprints/sundae-order-typed.cip57.json`,
  unchanged.

From lambdasistemi/cardano-ledger-rdf at commit
`330822e16712d4481c21da5169927623009d4764`, byte for byte (Apache-2.0):

- `packages/self-swap/rules/self-swap.shacl.ttl` is
  `docs/case-studies/2026-05-amaru-treasury/rule-set/rules/self-swap.shacl.ttl`:
  the shape that joins the producer of each input, and the shape that
  reads the output each input resolves to. Only the second can be checked
  by the examples of a package, which carry the outputs of the producers
  and no producing transaction.

Written for this repository: the notices (a warning and an information
result on a fee above zero), the destination rule and its overlay, the
rule that never fires (`packages/inert`), and the order, list and bare
blueprints (their schema shapes follow the CIP-57 subset `tx-rdf-core`
reads).

Written for this repository, run by the devnet acceptance
(`devnet/acceptance.sh`) and by the unit suite: `devnet/input-ceiling`
and `devnet/input-ceiling-conforming`, two rules over the resolved value
of the spending inputs, read from the output each input resolves to.

Written for this repository, for the signer view of datums (issue 54):
`packages/blueprints/blueprints/booking.cip57.json`, a datum of the shape
of a cardano-keri registration booking (a refund address, a deadline, a
deposit and a tip, with a list, a map and a nested constructor so every
field kind is typed). It is modelled on that shape, not copied: no
cardano-keri blueprint of a booking datum exists to copy.
`packages/blueprints/blueprints/hostile.cip57.json`, a blueprint whose
field title carries a tab, an escape, a bell and a right-to-left override, to
prove blueprint text reaches the terminal only through the view's filter.

From lambdasistemi/cardano-ledger-rdf at commit
`10a5fd7dbdc42eb1518cdc428718caa5573c9ee0` (tag v0.5.2.0, Apache-2.0):

- `packages/value-conservation/rules/value-conservation.shacl.ttl` is
  adapted from `tx-rdf-rules/test/corpus/shapes/value-conservation.shacl.ttl`:
  the comparison is reversed (a credential that gets back less than it
  spent minus the fee is the violation) and the query selects distinct rows.

Written for this repository: the examples of `packages/value-conservation`
and its manifest. The examples are built with the ledger: a producer paying
100 ada to one key and 50 ada to another, and a transaction spending both
with a fee of 1 ada, paying 99, 49 and 1 ada (satisfying) or 99, 20 and 30
ada (violating) to the two keys and a third.

From cardano-keri at commit `c5db90256bb29337f45fd88be4e6ac319ac539de`
(the last commit that touched `rules/nothing-but-payments.shacl.ttl`; the
repository head was `58f1c63e33ed2fc421993a6e096b10604d966b4b`):

- `packages/target-class-and-or/rules/nothing-but-payments.shacl.ttl` is the
  smallest part of `rules/nothing-but-payments.shacl.ttl` that shows both
  constructs: the shape that targets the class `cardano:Transaction` with
  `sh:targetClass`, and the one constraint that joins the labels of the
  overlay with `||` in a `FILTER`. The five overlay checks, the payer
  address constraint and the comments of the original are left out.

Written for this repository: the manifest and overlay of
`packages/target-class-and-or` (a payer key and an application script), and
its examples, which are the examples of other packages: `violating.hex` is
`packages/payment-minimum/examples/violating.hex` (an output of 5 ada at the
fixed key, which the overlay does not name) and `satisfying.hex` is
`packages/frozen-destination/examples/violating.hex` (an output at the script
the overlay names as the application).

Written for this repository, for the signer view of redeemers (issue 56):
`packages/blueprints/blueprints/redeemer.cip57.json`, the redeemer of a
validator of one constructor with three fields (`payee`, `bond`, `memo`), whose
titles are not in alphabetical order so the view's ordering by name shows, and
`packages/blueprints/blueprints/hostile-redeemer.cip57.json`, one field whose
title carries a tab, an escape, a bell and a right-to-left override, to prove
blueprint text of a redeemer line reaches the terminal only through the view's
filter.

From lambdasistemi/cardano-ledger-rdf at commit
`ef05ab1f0f034c658bf5ef206c2e38d0f9e2e463` (tag v0.6.3.0, Apache-2.0):

- `packages/register-advance`, the whole package, byte for byte
  (`test/fixtures/rule-set-packages/packages/register-advance` of that
  repository): the manifest, the blueprint of the spend redeemer of the
  `checkpoint_register` validator of cardano-keri, a rule about an advance, a
  producer output at the validator's script address and six example
  transactions as hex. Its own provenance note is
  `test/fixtures/rule-set-packages/ADVANCE-PROVENANCE.md` there. In short: the
  validator and its redeemer `Advance { payee_output_index, bond,
  successor_index }` (`bond = Keep | Deposit { signatures }`) are those of
  `onchain/validators/checkpoint_register.ak` at cardano-keri commit
  `58f1c63e`; the script hash is the one of the preprod deployment
  (`deploy/preprod/m1-manifest.json`, `checkpoint.policyId`); the blueprint is
  written there from that source, because `onchain/plutus.json` is not tracked in
  cardano-keri; the transactions are built in cardano-ledger-rdf, with the input
  ids of its builders, not the chain's. The preprod advance of the cardano-keri
  record (`7798182a7b8389dd0963dc4a7929516b8ed0635fe4bc43f0bdb4ebca7f3d8d2d`)
  has no recorded transaction bytes in any repository. cardano-keri carries no
  rule set package with this blueprint; this package is the one that does, until
  it does.
