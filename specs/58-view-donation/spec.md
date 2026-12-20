# Spec — 58 the signer view shows the treasury donation

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/58. Class:
changes behaviour (a new view line; a pin move).

## Story

A signer runs `cwt sign` on a bundle whose transaction donates to the treasury
(body field 22). In the signer view, before any passphrase, they see the
donation beside the fee, counted in their own flow, so a copy with a larger
donation no longer has the same view as the honest one.

## Requirements

- **pin-is-v0.6.2.0** — `cabal.project` pins lambdasistemi/cardano-ledger-rdf at
  the commit of tag v0.6.2.0 (it also carries the view reader escape fix,
  cardano-ledger-rdf #131, and the plutus data structure of every datum, #122), subdirs unchanged, with its `--sha256`; the
  comment names the tag.
- **donation-line** — a transaction with a donation shows one line `donation N
  lovelace` right after the fee line; the asset-flow section shows the
  library's `donation` row.
- **no-donation-no-line** — a transaction without a donation shows no donation
  line; every existing golden stays byte-identical except where the library's
  change is named in the PR body.
- **counted-in-own-flow** — wherever the view totals what leaves the signer's
  funds (the fee among it), the donation is counted the same way.
- **donation-copy-differs** — a bundle and a copy differing only by a larger
  donation have different views (a test states it, on cardano-keri's suspension
  refutation shape when it can be carried as a bundle, otherwise built in the
  test with provenance recorded).
- **mismatched-datum-flow-shown** — a bundle whose output datum, at a script the
  package's blueprints type, does not match the blueprint still shows the asset
  flow in the signer view.
- **docs** — docs/bundle.md (the view section) names the donation line.

## Out of scope

`cwt bundle check` without a rule set, which prints a summary line and no view;
certificate deposits and refunds (cardano-ledger-rdf #134).
