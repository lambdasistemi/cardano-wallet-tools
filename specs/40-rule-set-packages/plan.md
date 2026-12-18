# Plan — 40 rule set packages

## Dependency

`cabal.project` pins cardano-ledger-rdf. Until the project owner's note with
the 0.5.1.0 tag commit arrives, the slice builds against merged main
`3cd1f17` (PR #111 merged: loader, `cq-rdf rules`). The final head pins the
0.5.1.0 tag commit; re-pinning is one commit inside the slice, not a new
slice. Only `tx-rdf-core` and `tx-rdf-rules` subdirs, as today.

## Strategy

- Settings: `--rules DIR` now names a package directory; new
  `--rules-identity` / `CWT_RULES_IDENTITY` / `rules-identity`.
- Loading: `loadRuleSetPackage (Maybe PackageIdentity) DIR`; a refusal is
  rendered with the package directory and `renderPackageRefusal`.
  `Cardano.Wallet.Tools.Wallet.RuleSet` is deleted.
- Ledger `Rules`: the manifest/compile half is deleted; evaluation takes a
  `RuleSetPackage`. Evidence names, blueprints and overlay statements come
  from the package; the scripts the overlay names are derived from the
  package overlay's identifier IRIs; each graph is judged with
  `validateWithPackage`. Findings, evidence and typed-datum behaviour stay as
  at base.
- Output: `bundle check` prints the package line; `sign`'s review prints the
  identity line.
- Fixtures: `test/fixtures/rules` rule sets and the devnet
  `input-ceiling(-conforming)` become version 1 packages with examples;
  test support writes packages; a unit spec loads every package under the
  fixtures tree and asserts its examples hold. Provenance kept.
- Devnet acceptance: packages, pinned identities, a wrong-identity refusal.
- Docs: `docs/bundle.md` Rules section and `docs/wallet.md` point at the
  published specification; help goldens regenerated.

## Live boundaries

- Filesystem package read: through the loader, covered by unit fixtures.
- Devnet acceptance (hosted job `Devnet acceptance`): packages and pin on a
  real bundle. No preprod or mainnet.

## Slices

One bisect-safe behaviour slice, `rule-set-packages`, OWNER topology, one
final squashed commit. The reader swap, the fixtures and the docs move
together: removing the old reader without converting its fixtures does not
build.
