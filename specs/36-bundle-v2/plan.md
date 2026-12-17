# Plan — 36 bundle v2

## Dependency

No new dependency. Same `cardano-ledger-rdf` pin as #35 (commit 1067e6c,
`tx-rdf-core` and `tx-rdf-rules` only); when #37 re-pins to the `v0.5.0.0`
tag, this branch is rebased onto it. Lockness `Provider` already exposes
`providerTransactions` (`TxMaterial`: body, witness set, auxiliary data and
validity flag as the block holds them); Singular's devnet facade serves
`/api/v1/tx_cbor`, so `cwt send` can write v2 and the devnet acceptance can
prove it.

## Strategy

- `Bundle` reads and writes `version` 2 with `producers`; v1 unchanged.
- `Resolution` (pure) derives the required references from the decoded
  target bodies per position, checks producer envelopes and identities on the
  original body bytes, and resolves each reference against an earlier target
  or exactly one producer; every failure is a named `BundleRefusal` reported
  among the offline checks, so `bundle check`, `sign` and `submit` refuse
  alike, with or without rules.
- `Rules` builds each target's graph from the resolution: the target emitted
  with the resolved map (all three positions), plus the referenced-output
  evidence of each producing transaction (id + referenced outputs only),
  serialised with full-id node scoping (upstream lattice serialiser or
  equivalent). `resolved-inputs` is satisfied by a resolved v2 bundle.
- The signer view and asset-flow lines get the resolution, so input rows show
  address and value.
- `send --bundle` reads the producers of every reference through
  `providerTransactions`, rebuilds each complete transaction's bytes with the
  body bytes verbatim, and writes v2; if any producer cannot be read it writes
  v1 and says why on standard error.
- Fixtures: the self-swap shape and the Sundae order blueprint copied from
  cardano-ledger-rdf 1067e6c with provenance; synthetic Conway transactions
  (treasury-script producer, swap order) built by test support code with
  expected values taken from the producer (shape message, ledger tx id).

## Live boundaries

- Chain backend transactions read (Koios `tx_cbor`): proved on the devnet
  (hosted Devnet acceptance gains the v2 assertions on `send --bundle`).
- No preprod or mainnet.

## Slices

One bisect-safe behaviour slice, `bundle-v2`, OWNER topology, one final
squashed commit. A tag re-pin arriving from #37 is a rebase, not a slice.
