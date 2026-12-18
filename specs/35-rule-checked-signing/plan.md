# Plan — 35 rule-checked signing

## Dependency

`cabal.project` gains one `source-repository-package` for
`https://github.com/lambdasistemi/cardano-ledger-rdf` with `subdir: tx-rdf-core
tx-rdf-rules` and its `--sha256`. Pinned at commit
`1067e6cc8cf844572e9712b0d7a2b0b6c707f732` (head of cardano-ledger-rdf#104)
until the `v0.5.0.0` tag exists; the PR is not ready for review before the pin
names the tag's commit. Listing only those two subdirs makes the main library
unavailable to the solver (core-only). The rules library refuses `owl:imports`
and spawns nothing (offline).

## Strategy

- `ledger` compiles a rule set from bytes already read (shapes, overlay,
  blueprints, profile) and evaluates a decoded bundle against it, purely: one
  graph per transaction (`emit` with an empty resolved map — v1 inputs stay
  unresolved — the overlay entities and the blueprint index), serialised to
  Turtle, read back by the rules library under its limits, validated. Evidence
  is checked before any rule. It also renders the asset-flow view of a
  transaction from that graph.
- `wallet` owns the setting, the rule set file reading and path resolution, and
  calls the ledger evaluation from both `sign` and `bundle check`, so both share
  one evaluation and one rendering of refusals.
- `sign` order becomes: load rule set → read and check bundle (unchanged
  refusals) → evidence → rules → network magic, signer variable and witness
  path checks (unchanged) → view → open signer. The rule steps run only when a
  rule set is configured.
- The view: the asset-flow lines replace the "builder claims" lines of the
  signer view. Without a rule set, a view failure prints one line and does not
  refuse.

## Live boundaries

None new. Devnet acceptance (`nix run .#devnet-acceptance`) keeps signing
without a rule set and must stay green (display change only).

## Slices

One bisect-safe behaviour slice, `rule-checked-signing`, OWNER topology, one
final squashed commit. The tag re-pin, if it arrives after acceptance, is one
mechanical `build:` commit on the same PR (no behaviour change).
