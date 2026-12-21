# Spec: the test-only Singular input reaches no consumer (#61)

## User story

A maintainer of a flake that takes cardano-wallet-tools as an input, to get
`cwt` or its libraries, locks and evaluates that flake without inheriting any
input that only this repository's own tests use. Today every such consumer
inherits Singular and its whole input tree, including five relative `path`
inputs that Nix 2.24.9 rejects ("lock file contains unlocked input"), as
observed in lambdasistemi/amaru-treasury-tx#529 (run 50642742568).

## Requirements

- **consumer-lock-has-no-singular**: a minimal consumer flake, taking this
  repository as an input and using `packages.<system>.cwt`, locks with zero
  nodes for Singular and zero `path` nodes.
- **consumer-evaluates-on-nix-2-24-9**: that consumer evaluates under Nix
  2.24.9, the version that failed downstream; otherwise the PR states why it
  cannot be shown.
- **consumer-check-is-hosted-and-can-fail**: the check behind the two rows
  above runs in a hosted CI job, and carries a control that shows the same
  check reports the defect for a consumer of the base revision (5581803).
- **devnet-acceptance-coverage-kept**: `nix run .#devnet-acceptance` still runs
  the devnet acceptance of `cwt submit` and `cwt send` against the bundle of the
  same Singular revision (6193aa6537b46020e7b2c192c559d6c6566b15fa), in CI, with
  the same command and no extra argument.
- **root-flake-has-no-test-only-input**: the root `flake.nix` declares no input
  used only by this repository's tests.

## Rejection behaviour

- The consumer check fails (non-zero) when the consumer lock holds any Singular
  node or any `path` node, and names the count of each.
- The control fails the job when the check does not find the defect in the
  base-revision consumer, so a check that cannot see Singular cannot pass.

## Observable success

All hosted CI jobs green on the PR head, including the devnet acceptance and the
new consumer job; the PR body carries the node counts before and after.

## Non-goals

No change to Haskell code, behavioural tests, help, docs, the devnet acceptance
script's assertions, the bundle format, or release-please files.
