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

## Out of scope

A signing record beside each witness (#92), several signers writing in one
directory, and the output of `submit` (#99).
