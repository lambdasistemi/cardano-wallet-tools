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

- [x] chain-backend: `ChainBackend` record (haskell-lockness provider and submitter pinned at 666bf3e); `runWallet` takes it; `koiosChainBackend` from the provider settings; `cwt` and the mount example pass it
- [x] provider-settings: Koios URL, token file, network-time directory in the shared settings (flag, environment, config); token never printed
- [x] network-agreement-online: bundle, settings and provider magic compared before any send, all three named on refusal; unknown provider network refuses sending
- [x] wallet-submit: `submit BUNDLE --witnesses …` pairs witnesses by signature, every check before the first send, chained transactions resolved, exit statuses 0, 10, 11, 12, 13, 15, and 26 when the receipt copy was not written after everything was sent
- [x] submit-recovery: ordered sends confirmed one by one; rerun skips included transactions; an uncertain answer stops with per-transaction confirmed / sent-unknown / not-sent; receipt with the bundle-bytes hash on stdout and `--receipt`
- [x] singular-bundle-devnet: a hosted job on Singular's devnet facade: `cwt create`, funded by `devnet --fund-address`, the chained bundle Singular main writes (three transactions at 6193aa6), `cwt bundle check`, `cwt sign`, `cwt submit` lands all three; rerun skips all; a run interrupted after the first resumes with the rest; a wrong-key control is refused with 10 and lands nothing
- [x] docs-regenerated-submit: snapshots, mount corpus and `docs/wallet.md` cover `submit` and the exit table
