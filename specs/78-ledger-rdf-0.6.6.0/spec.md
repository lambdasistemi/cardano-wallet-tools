# Spec — 78 move to cardano-ledger-rdf v0.6.6.0

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/78. Class:
keeps behaviour, as a dependency move. Hosted CI is the gate, with one review
before the ticket owner marks the PR ready.

## Story

A signer's rule-set package gives an overlay entity its `cardano:bech32`
(ledger-rdf #127), and a rule distinguishes a pointer stake reference from none
(#126). cwt links v0.6.4.0, which has neither. After this change cwt links
v0.6.6.0, which carries both, plus the deposit rows of the asset-flow view (#134).

## Requirements

- **pin-is-v0.6.6.0** — `cabal.project` pins cardano-ledger-rdf at the v0.6.6.0
  tag commit, with the `--sha256` the prefetch gives, and `flake.lock` follows.
  The repository's pin test (LedgerPinSpec, if it names the version) names
  v0.6.6.0.
- **behaviour-follows-the-pin** — every test passes on the new pin. Where a
  golden or snapshot changes, the change is exactly what the new ledger-rdf
  release does (a deposit row, an overlay literal, a pointer edge), and each
  changed golden is named in the decision record with the ledger-rdf issue that
  causes it. No cwt code changes, except where an API changed. Any such change is
  named.
- **overlay-literal-reaches-cwt** — one cwt test loads a package overlay that
  gives an entity a `cardano:bech32` literal, and shows the literal in the graph
  cwt builds, so the reason for the move is exercised in cwt.
- **docs** — the docs that name the ledger-rdf version name v0.6.6.0.

## Out of scope

New cwt features using the deposit rows.
