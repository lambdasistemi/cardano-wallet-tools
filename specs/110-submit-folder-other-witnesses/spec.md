# Spec — 110 `submit` takes a witness folder that holds other bundles' witnesses

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/110. Class:
changes behaviour (`submit --witnesses DIR`).

## Story

One folder of witness files often serves several bundles: `cwt sign` writes
each witness beside its bundle, and a signer who signs several bundles keeps
them together. `cwt submit BUNDLE --witnesses DIR` reads every `.witness` file
of `DIR`. It refuses with status 10 as soon as one of them belongs to another
bundle: "the witness carrying the public key … verifies against no transaction
of the bundle". After this change, a folder that holds the witnesses the
bundle needs is enough, whatever else it holds.

## Requirements

- **folder-uses-what-fits** — for a directory given with `--witnesses`,
  `submit` uses each witness file that verifies against the body of a
  transaction of the bundle with a key that transaction needs. It sets aside
  every other `.witness` file of that directory: those that verify against no
  transaction of the bundle, and those whose key no transaction needs. A file
  set aside is never attached to a transaction.
- **set-aside-named** — `submit` names on standard error each file it set
  aside and why, apart from the files it used. The why is either "verifies
  against no transaction of the bundle" or "carries a key no transaction of
  the bundle needs". The names come before anything is sent, and the files are
  listed in name order.
- **missing-still-refused** — when a needed witness is still missing after the
  folder is read, `submit` refuses as today, with status 10, before anything
  is sent. The refusal names the key hash and the place.
- **named-files-unchanged** — a witness file named on its own with
  `--witnesses FILE`, or found beside the bundle without `--witnesses`, is
  checked as today. A named file that verifies against no transaction, or
  carries a key no transaction needs, is still refused. Only a directory's
  extra files are set aside.
- **unreadable-still-refused** — a `.witness` file of the directory that
  cannot be read or decoded is refused, as today. Being set aside needs a
  witness that was read.
- **same-key-twice** — two files in the directory that witness the same
  transaction with the same key are refused, as today.
- **docs** — the help of `--witnesses` and docs/wallet.md say what a
  directory may hold and that the extra files are named and set aside.

## Decisions

- Duplicates are checked first. Two files that witness the same transaction with the same key are refused over every witness read, held or pending, needed key or not, before anything is announced.
- A witness for a transaction already on the chain, named or listed, is set aside with a third reason, "is for a transaction already on the chain". The two reasons of set-aside-named apply to transactions still to send. Without the third reason, a resumed `submit` would call such a file used, or give a false reason.
- "Used" keeps its meaning on main: a file read and paired with the body it verifies against. A file set aside is never announced as used. Both lists are decided once the chain is read, because the third reason needs it. A run that stops before the chain answers (the networks disagree, the provider is unavailable) names the set-aside files and the failure, not the paired ones.
- A file that cannot be read or decoded refuses before any witness is classified, so no set-aside file is named on that path. Nothing is sent.

## Out of scope

The output of `submit` (#99); a signing record beside each witness (#92);
`sign` and the files it writes.
