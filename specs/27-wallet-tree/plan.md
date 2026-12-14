# Plan (#27)

## Strategy

The wallet tree is a public sublibrary `wallet` built on `opt-env-conf`
(0.13, as Singular pins). It owns every wallet setting and its runner;
hosts mount it with `opt-env-conf`'s `commands`/`command` and nothing
else. `cwt` becomes a thin `app/Main.hs`: program identity plus the tree
at top level. The existing vault, sign and ledger modules keep their
behaviour; their `optparse-applicative` surfaces are replaced by the
tree's settings.

The mount test program lives in this repository as an executable
(`wallet-host-example`) with a `wallet` subcommand and one unrelated
command. The hosted suite runs both binaries over one recorded corpus of
command lines and compares stdout, stderr and exit status after replacing
the invocation prefix.

Identity: the commit is injected by the flake at build time from
`self.rev` / `self.dirtyRev`; a developer build outside the packaging says
`unknown`. A flake check runs the packaged `cwt --version` and compares
it to the flake revision.

Docs: one generator in the library renders the page from the tree for a
given prefix; `docs/wallet.md` is its output for `cwt`; the suite fails
on drift.

## Constraints

- No node dependency (epic #18). The core `library` stanza gains no
  dependency (WASM portability); `opt-env-conf` enters only `wallet` and
  the executables.
- `-Werror`, fourmolu, hlint, cabal-fmt, `cabal check` as today.
- Command names (desk answer, 2026-12-14): `create`, `address`,
  `sign BUNDLE`, `submit BUNDLE --witnesses …`, `seal` (was `vault seal`),
  `sign-tx` (was `sign`), `bundle check`.
- Settings names are not frozen (operator decision pending): the
  environment prefix and the config-file source are one parameter of the
  mount; `cwt` passes the default (`CWT_`, its own config file). Snapshots
  and docs are generated, so a later naming decision is a regeneration.
- Submit: the runner takes the narrowest record of functions it needs
  (send, and the reads that confirm); `cwt` supplies it by wrapping the
  existing Koios backend package, never a new HTTP client here, never a
  node socket; no dependency on Singular.

## Slices (bisect-safe, in order)

1. **wallet-tree-and-cwt** — the `wallet` sublibrary with the existing
   verbs under their frozen names, `cwt` on it, `--version` with commit,
   help bar, usage errors, help snapshots, the mount example and its
   byte-equality suite, the docs page and its drift check, the
   flake/CI wiring of the new checks. Closes acceptance 1 and 2 for the
   verbs present.
2. **offline-wallet-verbs** — vault creation (new key), address, signing a
   bundle into witness files, each with help, examples, snapshots, corpus
   lines and docs regenerated. Reference behaviour: Singular
   `wallet create/address/sign` (`/code/singular-wallet-compat`,
   `offchain/cli/src/Singular/CLI/{Command,Sign,Passphrase,Vault}.hs`),
   read for behaviour, never copied blindly. The new settings (network
   magic, development passphrase) join the shared settings group, so a
   host's own command gets them unchanged. `sign` reuses the bundle
   codec and checks of `cardano-wallet-tools:ledger` and the existing
   vault reader. It signs through `Ledger.Witness.detachedWitness`,
   because the `sign-tx` attach path refuses indefinite-length bodies
   (`AttachWitnessIndefiniteUnsupported`). The signer view is computed
   from the decoded ledger body (outputs, fee), not from the bundle's
   claims. No haskell-lockness dependency in this slice.
3. **submit-and-devnet** — submit of a signed bundle through the host's
   backend record, `cwt` wrapping the Koios backend package, plus the
   devnet run signing a bundle written by Singular main. Closes
   acceptance 3. If the Koios backend package is not consumable from this
   repository, the failing step goes to the desk as a question; no client
   is written here.

## Live boundaries

Slice 3 only: a local devnet and the chain provider. Throwaway keys,
`TMPDIR` under the lane's temporary root, never preprod.
