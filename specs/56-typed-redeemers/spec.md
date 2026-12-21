# Spec — 56 the signer view shows each redeemer with what it drives and its typed fields

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/56. Class:
changes behaviour (signer view).

## Story

A cardano-keri user signs a checkpoint advance from the view alone. Today the
redeemer is an unlabelled `Constr` term, and its target is a bare input
reference or policy hash. After this change, the redeemer line names what it
drives as the rest of the view names it, and its fields carry the names that
the package's blueprint gives them (the payee output index, the bond).

## Requirements

- **pin-is-v0.6.3.0** — cwt pins cardano-ledger-rdf v0.6.3.0
  (ef05ab1f0f034c658bf5ef206c2e38d0f9e2e463). Every existing test and golden
  passes unchanged across the pin move, or changes only where that release's
  emitter adds triples.
- **redeemer-target-named** — each redeemer line shows the item it drives, as
  today (found by the ledger index): the spent input's reference, the minting
  policy, the reward account, the certificate's index and kind, the voter, or
  the proposal's index. Where the view names that item elsewhere from the
  overlay (the label of the input's payment credential, of the policy, or of
  the reward account's credential), the redeemer line carries the same label.
  An input the bundle does not resolve says `unresolved`, as its input row does.
- **redeemer-typed** — when the rule set package has a blueprint for the
  script the redeemer runs, and the blueprint decodes the redeemer, its data is
  shown by the names the blueprint gives its fields, after the constructor
  index (`Constr 0 {payee: 1, bond: 5000000}`), in the same notation as typed
  datums. A redeemer the blueprint does not decode is shown raw, followed by
  the line `redeemer does not match the blueprint of its script`. With no
  blueprint for that script, or no rule set, it is shown raw, as today. The
  script is the one the ledger runs for that purpose: the spent output's
  payment script, the policy, the reward account's script, the certificate's
  or voter's script credential, or the guardrail script of the proposal.
- **keri-advance** — a test on a cardano-keri checkpoint advance shows the payee
  index and the bond by name. The package is `register-advance` from
  cardano-ledger-rdf v0.6.3.0, the only package carrying the checkpoint-register
  blueprint, written from the cardano-keri validator at 58f1c63e; the advance is
  built by ledger-rdf (the preprod advance has no recorded CBOR). Provenance is
  recorded (answer A-001). A control in which
  the redeemer's fields do not match makes the mismatch line appear.
- **view-unchanged-otherwise** — without a rule set, or for a transaction with
  no redeemers, the view is byte-identical to today's. Names go through the
  same terminal-safe filter; bytes are hex.
- **docs** — docs/bundle.md describes the redeemer lines (target, label, typed
  fields, the mismatch line) with an example the tests generate or check.

## Out of scope

Checking redeemers against the script integrity hash (the line keeps saying
they are not checked). Showing the cost of a redeemer beyond its execution
units.
