# Tasks (#27)

## Slice wallet-tree-and-cwt

- [ ] wallet-sublibrary: public `wallet` sublibrary on `opt-env-conf` with the mount parameter, the parser of the existing verbs (`seal`, `sign-tx`, `bundle check`) and the runner; core library dependency set unchanged
- [ ] cwt-on-the-tree: `app/Main.hs` is identity plus the tree; `optparse-applicative` gone from touched stanzas; existing command-line specs pass under the new names
- [ ] cwt-identity: `cwt --version` prints `cwt <version> (commit <rev>)` on the packaged build, first help line, flake check comparing it to the flake revision, wired in hosted CI
- [ ] help-bar-and-usage-errors: overview within 40 lines, per-command help with descriptions, defaults, variables and examples; usage errors one line + usage + pointer, exit 2; nearest-command suggestion
- [ ] help-snapshots: committed snapshots of the overview, every command's help and the version line, compared and bar-checked in the hosted suite
- [ ] wallet-host-example: executable mounting the tree under `wallet` beside an unrelated command; byte equality with `cwt` over the help pages and the command-line corpus, after prefix replacement
- [ ] wallet-docs-page: `walletDocs` generator, `docs/wallet.md` committed for `cwt`, in the MkDocs nav, drift check in the hosted suite

## Slice offline-wallet-verbs

- [ ] wallet-create: `create` makes a new key into a vault (exclusive 0600), with help, example, snapshot, corpus lines
- [ ] wallet-address: `address` prints the vault's address for a network magic
- [ ] wallet-sign-bundle: `sign BUNDLE` checks the bundle offline and writes one witness file per transaction
- [ ] docs-regenerated: snapshots and docs page regenerated for the new verbs; mount equality extended to them

## Slice submit-and-devnet

- [ ] submit-backend-record: narrowest submit backend record; `runWallet` takes it
- [ ] cwt-koios-backend: `cwt` wraps the existing Koios backend package into the record
- [ ] wallet-submit: `submit BUNDLE --witnesses …` pairs, plans, sends and confirms, refusals before the first send
- [ ] singular-bundle-devnet: a bundle written by Singular main signed by `cwt` with a throwaway vault and submitted on a devnet, in a hosted job
