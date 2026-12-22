# Spec — 102 sign names output rows as it names input rows

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/102.
Parent: #95. Narrow slice of findings 3 and 4 of the 0.9.1 co-signer review.
Class: changes behaviour (the text of the output rows of the signer view
that `cwt sign` prints on standard error).

## Story

A co-signer runs `cwt sign` on the treasury disbursement bundle with the
internal-movement rule set package. Today the ten spending inputs from the
Network Compliance treasury carry `(network_compliance treasury)` on their
rows, but the rows of the outputs, printed first, show bare addresses:
`output 0: addr1xyezq8wpa…` and `output 1: addr1x90mk0jjj…`. The names
appear only in the asset-flow table about seventy lines later. After this
change, `output 0` carries `(network_compliance treasury)` and `output 1`
carries `(core_development treasury)` on their own rows, exactly as an input
row from the same address does. An address no overlay names stays as it is.

## Requirements

- **output-rows-carry-package-names** — under a rule set package whose
  overlay labels the payment credential of an output's address, the row
  `  output <index>: <address> …` carries that label right after the
  address, in the same form the input row for the same address carries it.
  On the treasury bundle (`test/fixtures/signer-view/treasury-bundle.json`)
  with the internal-movement package: output 0 carries
  `(network_compliance treasury)`, output 1 carries
  `(core_development treasury)`.
- **output-rows-carry-local-names** — with `--local-overlay` naming the
  payment credential of an output's address, that output's row carries the
  label as the view shows local labels on input rows (with its `[local]`
  mark).
- **unnamed-outputs-unchanged** (control) — an output whose address no
  overlay names prints byte-for-byte as on `origin/main`: output 2 of the
  treasury bundle under the package alone, and every output row of a run
  with no rule set and no local overlay.
- **other-lines-unchanged** — every line of the view other than the output
  rows is byte-for-byte as on `origin/main` for the same command: the
  tab-separated asset-flow rows, the input, collateral, return and reference
  rows, the rule reports, the rule set and local overlay lines.
- **exit-statuses-unchanged** — exit statuses and standard output of `sign`
  unchanged.
- **docs-say-output-rows-named** — docs/bundle.md, section on the view
  (the paragraph listing which rows carry the label of the overlay entity),
  names output rows among them.

## Decisions

- **One lookup.** The output row takes its label from the same function the
  input rows use (`Cardano.Wallet.Tools.Ledger.SignView`: the payment
  credential of the address looked up in the overlay's names, as
  `outputText` / `labelText` do). No second lookup, no second filter.
- **Which overlay.** The overlay the view already reads for input rows: the
  package's, joined with the local overlay and its labels marked, as
  `runSignWith` passes it to `signerView`. Nothing new is read.
- **Where.** Standard error only, the output rows of `signerView`. The
  asset-flow table keeps its own labels and stays as it is.
- **Not taken.** Provenance marks and "unnamed" marks, names on required
  signers, reference inputs, withdrawals or collateral return beyond what
  they already carry (#79); net flow, ADA units, dates (#81); the `sign-tx`
  path (#47); any change to the bundle, witness, overlay or rule set
  formats.

## Model

- Modules: `Cardano.Wallet.Tools.Ledger.SignBundle` (`signerView`) renders the
  output rows; `Cardano.Wallet.Tools.Ledger.SignView` owns the overlay names
  and the label lookup the input rows use, and exports what `signerView`
  needs. No new module, no new dependency direction.
- Data: no new type; `Names` as it is.
- Functions: no new public signature is required; if one is exported from
  `SignView`, it is the existing lookup, not a new one.
