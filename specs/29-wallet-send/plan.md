# Plan (#29)

## Where the transaction is assembled (decided here)

In this repository's `ledger` sublibrary, on `cardano-ledger-api`, not in
cardano-tx-tools' `tx-build`. cardano-tx-tools#159 makes cardano-tx-tools
depend on this repository for custody; a `wallet` → `tx-build` edge would
then be a package cycle, and cabal-install 3.16.1 rejects package cycles
even when no component cycles: a two-package probe (`pkg-a:wallet` →
`pkg-b:build`, `pkg-b` → `pkg-a`) fails with "cyclic dependencies;
conflict set: pkg-a, pkg-b"; the same probe without the back edge
resolves. `tx-build` would also bring plutus-core into the plan. Minimum
ada and the minimum fee come from `cardano-ledger-api` itself. The PR
body records this; constitution principle V is amended to say assembly of
the wallet's own payments lives in the ledger layer for this reason.

## Strategy

- The pure core (`lib`) gains token-aware selection over an abstract
  value (asset → quantity) with the output minimum and the fee supplied as
  functions, the same shape as the existing `Strategy` (reference type
  abstract, no ledger types, WASM-portable). The lovelace-only
  `selectInputs` has no product caller; the new selection subsumes it in
  the same module, and whatever of it becomes dead goes in the same diff.
- The `ledger` sublibrary instantiates it with ledger values: minimum ada
  from `getMinCoinTxOut`, the fee from the ledger's estimate with one key
  witness, iterated until the fee no longer changes; it turns the
  provider's protocol parameters and outputs into ledger values and
  builds the unsigned Conway body.
- The `wallet` sublibrary adds `send`: reads through `ChainBackend`,
  the three-way network check, the summary and confirmation, then either
  the existing sign-and-submit path or the bundle writer.

## Constraints

- The core `library` stanza gains no dependency.
- `-Werror`, fourmolu, hlint, cabal-fmt, `cabal check` as today.
- Settled by #27, not reopened: the tree's settings, signer choice,
  network identity, the exit table, submit recovery, the sign rollback
  window (accepted residual).

## Slices (bisect-safe, in order)

1. **token-aware-selection** — the core selection and the ledger
   instantiation (minimum ada, fee, body), each with property tests in
   the hosted unit suite. No command yet.
2. **send-command** — the command, summary, confirmation, refusals, both
   signer paths, exit table, help, snapshots, docs, mount corpus, and the
   devnet legs in the hosted devnet job, with the command line the desk decided (spec.md, send-command).

## Live boundaries

Slice 2 only: the devnet of the existing `devnet-acceptance` app
(Singular's `devnet` program behind its Koios-shaped facade). A wallet
holding a native token is test setup there; if the facade cannot serve
an address query, protocol parameters, or a token-holding wallet, that
is a question to the ticket owner, never a client written here.
Throwaway keys, `TMPDIR` under the lane's temporary root.
