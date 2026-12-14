# Tasks (#27)

## Slice wallet-tree-and-cwt

- [x] wallet-sublibrary: public `wallet` sublibrary on `opt-env-conf` with the mount parameter, the parser of the existing verbs (`seal`, `sign-tx`, `bundle check`) and the runner; core library dependency set unchanged
- [x] cwt-on-the-tree: `app/Main.hs` is identity plus the tree; `optparse-applicative` gone from touched stanzas; existing command-line specs pass under the new names
- [x] cwt-identity: `cwt --version` prints `cwt <version> (commit <rev>)` on the packaged build, first help line, flake check comparing it to the flake revision, wired in hosted CI
- [x] help-bar-and-usage-errors: overview within 40 lines, per-command help with descriptions, defaults, variables and examples; usage errors keep opt-env-conf's own message and status 1 (decision: native rendering, no wrapper), so the one-line usage, `--help` pointer, exit 2 and nearest-command lines of the bar are not met; tree refusals have their own documented statuses (20, 21, 22)
- [x] help-snapshots: committed snapshots of the overview, every command's help and the version line, compared and bar-checked in the hosted suite
- [x] wallet-host-example: executable mounting the tree under `wallet` beside an unrelated command; byte equality with `cwt` over the help pages and the command-line corpus, after prefix replacement
- [x] wallet-docs-page: `walletDocs` generator, `docs/wallet.md` committed for `cwt`, in the MkDocs nav, drift check in the hosted suite

## Slice offline-wallet-verbs

- [x] network-and-passphrase: network magic in the shared settings (flag, environment, config); development passphrase variable on development networks only, refused by name on mainnet, preprod and preview and when empty; descriptor wins
- [x] wallet-create: `create` makes a new key into a vault (exclusive 0600, existing path refused) and prints its enterprise address; status 23 on refusal
- [x] wallet-address: `address` prints the vault's enterprise address for the network magic; status 24 on refusal
- [x] wallet-sign-bundle: `sign BUNDLE` checks the bundle offline, refuses a magic mismatch and a vault that is not a signer, shows the signer view before the passphrase, and writes one raw-pair witness file per transaction, signed over the ledger body hash by the vault key (not the `sign-tx` pipe; extended keys included), all paths checked first, exclusive create; status 25 on refusal; a failed cleanup names the files left behind, and a replacement inside the rollback window is an accepted limit (desk ruling)
- [x] bundle-cross-reader: cases as tests (no stateToken, indefinite-length body, chained transaction, wrapped witness accepted, flipped signature refused); common profile and the Singular-side changes recorded in `docs/bundle.md`; vaults of both descriptions open
- [x] docs-regenerated: snapshots and docs page regenerated for the new verbs; mount equality extended to them

## Slice submit-and-devnet

- [ ] submit-backend-record: narrowest submit backend record; `runWallet` takes it
- [ ] cwt-koios-backend: `cwt` wraps the existing Koios backend package into the record
- [ ] wallet-submit: `submit BUNDLE --witnesses …` pairs, plans, sends and confirms, refusals before the first send
- [ ] singular-bundle-devnet: a bundle written by Singular main signed by `cwt` with a throwaway vault and submitted on a devnet, in a hosted job
