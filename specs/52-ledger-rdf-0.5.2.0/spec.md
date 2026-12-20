# 52 — cwt reads rules that check value conservation

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/52

## User story

A signer gives `cwt sign --rules` (or `cwt bundle check`) a rule set package
whose rule checks "paid equals owed": `SUM` with `GROUP BY`, a subquery,
integer arithmetic in `FILTER`, `SELECT DISTINCT`. cwt loads it and judges the
transaction, instead of refusing the package at load.

## Requirements

- **pin-is-v0.5.2.0** — `cabal.project` pins lambdasistemi/cardano-ledger-rdf at
  `10a5fd7dbdc42eb1518cdc428718caa5573c9ee0` (tag v0.5.2.0), subdirs unchanged,
  with its `--sha256`; the comment names the tag.
- **value-rule-package-loads** — a version 1 rule set package in the unit
  fixtures whose rule uses `SUM`/`GROUP BY`, a subquery, `FILTER` arithmetic and
  `SELECT DISTINCT` loads through cwt's package loader, and its examples hold
  (a paying transaction passes, an underpaying one is reported). At the old pin
  the same package is refused at load (RED evidence).
- **existing-behaviour-kept** — every existing unit, devnet acceptance and
  golden keeps passing; a golden that changes because the library changed is
  named in the PR body with the reason.
- **provenance-recorded** — `test/fixtures/rules/PROVENANCE.md` names the source
  commit of any file copied from cardano-ledger-rdf.
- **docs-name-the-subset** — wherever cwt's docs state which constructs a rule
  may use, they name the added ones.

## Out of scope

- Releasing: the release goes through the repository's release-please PR after
  merge.
- Any cardano-ledger-rdf change after v0.5.2.0 (#120 and later move the pin again).
