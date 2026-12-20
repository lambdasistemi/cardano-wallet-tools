# Spec — 55 the signer view shows scripts, certificates and withdrawals

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/55. Class:
changes behaviour (what `cwt sign` and `cwt bundle check` print before the
passphrase).

## Story

A signer runs `cwt sign BUNDLE --rules PACKAGE` and, before any passphrase, sees
every script the transaction carries or places, every certificate and every
withdrawal, so that a bundle with a foreign script, a deposit or a withdrawal
added no longer has the same view as the honest one.

## Requirements

- **reference-script-shown** — each output (and the collateral return) that
  carries a reference script shows the script's hash, its language (native,
  Plutus V1/V2/V3) and its size in bytes, with the overlay's name for that
  script hash when the package's overlay declares one.
- **witness-scripts-shown** — a section lists each script in the witness set by
  hash and language, named from the overlay when declared; the section states
  its absence when the witness set has none.
- **certificates-shown** — a section lists each certificate in body order by
  kind (registration, deregistration, delegation, DRep and committee
  certificates, pool certificates) with its credential (key hash or script hash,
  named from the overlay when declared) and, where the certificate carries one,
  its deposit or refund amount, pool or DRep target; absence stated.
- **withdrawals-shown** — a section lists each withdrawal with its reward address
  and amount in lovelace, named from the overlay when declared; absence stated.
- **foreign-script-visible** — a bundle whose transaction differs from another
  only by one more witness-set script has a different view (a test states it).
- **existing-lines-unchanged** — on bundles with none of these, every existing
  golden is byte-identical except for the new sections' absence lines.
- **terminal-safe** — no new line carries control or format characters (names
  pass through the view's `visible` filter; hashes are hex).
- **docs** — docs/bundle.md (the view section) describes the new lines.

## Acceptance evidence

A golden of the view on a bundle covering an output with a reference script, a
witness-set script, at least one stake certificate with a deposit and one
withdrawal; a cardano-keri registry deploy transaction is the preferred real
example when it can be carried as a bundle; provenance recorded.

## Out of scope

Redeemers typed (#56); datums (#54); the treasury donation (#58).
