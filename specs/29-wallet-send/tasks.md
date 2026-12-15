# Tasks (#29)

## Slice 1: token-aware-selection

- [x] token-aware-selection-core — selection over an abstract value with minimum and fee functions; lovelace-only path folded in
- [x] selection-properties — property tests for every slice-1 invariant in the hosted unit suite
- [x] ledger-payment-build — ledger instantiation: minimum ada, fee fixpoint, unsigned body, summary, with tests

## Slice 2: send-command

- [x] send-command-tree — `send` in the tree, settings per Q-001, exit table rows
- [x] send-network-and-summary — three-way network check, summary, confirmation
- [x] send-signer-paths — vault sign-and-submit; bundle for the external signer
- [x] send-help-docs-mount — help, snapshots, docs page, mount corpus
- [x] send-devnet-acceptance — devnet legs through `cwt` and the mount host, external path, in the hosted job
