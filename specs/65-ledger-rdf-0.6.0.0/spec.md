# 65 — cwt reads rules that use sh:targetClass and || in FILTER

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/65

## User story

A cardano-keri user gives `cwt sign --rules` (or `cwt bundle check`) the
cardano-keri signer rule set package, whose shapes target classes with
`sh:targetClass` and whose rules use `||` in `FILTER`. cwt loads it and judges
the transaction, instead of refusing the package at load.

## Requirements

- **pin-is-v0.6.0.0** — `cabal.project` pins lambdasistemi/cardano-ledger-rdf at
  `a173eb6f2103dbe17a73cebce7d16882866dabc8` (tag v0.6.0.0), subdirs unchanged,
  with its `--sha256`; the comment names the tag.
- **target-class-or-package-loads** — a version 1 rule set package in the unit
  fixtures whose shape uses `sh:targetClass` and whose rule uses `||` in
  `FILTER` loads through cwt's package loader, and its examples hold (a
  conforming transaction passes, a violating one is reported). At the old pin
  the same package is refused at load (RED evidence).
- **existing-behaviour-kept** — every existing unit, devnet acceptance and
  golden keeps passing; a golden that changes because the library changed is
  named in the PR body with the reason. The library's breaking changes (the
  record `Shape` gains `shapeClasses`; `Filter` gains `Or`) are absorbed
  wherever cwt builds or matches them.
- **provenance-recorded** — `test/fixtures/rules/PROVENANCE.md` names the source
  commit of any file copied from cardano-ledger-rdf or cardano-keri.
- **docs-name-the-subset** — wherever cwt's docs state which constructs a rule
  may use, they name `sh:targetClass` and `||`.

## Out of scope

- Releasing: the release goes through the repository's release-please PR after
  merge.
- The asset-flow donation row (cardano-ledger-rdf #129, not released; #58 moves
  the pin again).
