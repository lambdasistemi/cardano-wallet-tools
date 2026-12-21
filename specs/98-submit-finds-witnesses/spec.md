# Spec — 98 `submit` finds the witnesses `sign` wrote

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/98. Class:
changes behaviour (the default of `submit` without `--witnesses`).

## Story

`cwt sign BUNDLE` writes one witness file per transaction,
`<transaction identity>.witness`, in the bundle's directory unless `--out`
names another. `cwt submit BUNDLE` without `--witnesses` reads none of them and
refuses with "needs a witness for the key hash … and none was given". After this
change, signing and then submitting the same bundle needs no option.

## Requirements

- **witnesses-beside-the-bundle** — without `--witnesses` (option, variable or
  configuration key), `submit` reads, for each transaction of the bundle, the
  file `<transaction identity>.witness` in the bundle's directory: the name
  `sign` writes (Sign.hs). A missing file is not an error in itself. It reads no
  other file there, so a witness of another bundle in the same directory is
  never used.
- **files-named** — `submit` names on standard error each witness file it used,
  in the order of the transactions, with `--witnesses` or without.
- **missing-names-the-place** — when a witness is still missing, the refusal
  names the key hash, as today, and where `submit` looked: the bundle's
  directory and the file name it expected, or the paths given with
  `--witnesses`.
- **explicit-unchanged** — with `--witnesses`, `submit` reads exactly the paths
  given, as today, and the default is not added to them.
- **sign-then-submit** — the devnet acceptance, or a unit test through the
  real command, runs `sign` and then `submit` on the same bundle with no
  `--witnesses` and no `--out`, and the transaction is sent.
- **docs** — the help and docs/wallet.md of `submit` say where it looks
  without `--witnesses`. Docs/bundle.md shows the sign-then-submit flow
  without the option.

## Decisions

- **Default witnesses:** without `--witnesses`, `submit` opens only `<transaction identity>.witness` for each transaction of the bundle, in the bundle's directory (the current directory for a bare file name). A missing file is skipped, and a stray `.witness` there is never opened. The name comes from one module shared with `sign`.
- **Read failures:** a default file that exists but cannot be read or decoded is refused, with status 10, before anything is sent. A directory at that exact name counts as absent.
- **Naming:** each file used is named on standard error before planning, in the order of the transactions. The missing-witness refusal adds where `submit` looked: the directory and the expected name, or the paths given.
- **Acceptance:** the devnet acceptance runs `sign` and then `submit` on one bundle with neither `--witnesses` nor `--out`.
- **Not taken:** reading every `.witness` in the directory. A bad file of another bundle would then stop the run.

## Out of scope

A signing record beside each witness (#92), several signers writing in one
directory, and the output of `submit` (#99).
