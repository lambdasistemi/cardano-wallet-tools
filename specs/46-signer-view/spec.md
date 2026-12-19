# Spec — 46 the signer's view shows what a treasury signer must see

Issue: lambdasistemi/cardano-wallet-tools#46 (parent #45). Class: changes
behaviour (what `cwt sign` prints before the passphrase).

## Story

As a treasury signer, I run `cwt sign BUNDLE` and observe, before any
passphrase is asked, the transaction's metadata, required signers, validity
interval, reference inputs, collateral and redeemers, with overlay names on
every address and credential.

Observed at base 7ebd3a5, on the version 2 bundle of mainnet transaction
`a9b369244d7cd1e2807db56e680d70fc508f0ecc81aec2a057b2600c3e5bdaf5` with the
treasury rule set package: the view shows the fee, the outputs, the asset
flow (resolved inputs, outputs, the withdrawal) and nothing else. Asset-flow
input rows at the `network_compliance treasury` address carry no name; the
output rows at the same address do.

## Requirements

- view-lists-every-table-row: on that bundle and package, the view shows each
  row of the issue's table — the label 1694 metadata (event `disburse`, the
  description joined, destination `core_development`), required signers
  `8bd03209…` and `f3ab64b0…`, invalid hereafter slot 206668799, the 4
  reference inputs, collateral input `862968f6…#1`, total collateral 2171684
  lovelace, collateral return 399986143455 lovelace, 10 spend redeemers whose
  data shows 409100000000 and 1 reward redeemer.
- metadata-chunks-joined: a metadata list whose items are all text strings is
  shown as one text, its items concatenated in order, marked as joined.
- names-on-input-collateral-reference-rows: input, collateral input,
  collateral return and reference input rows carry the label of the overlay
  entity that declares their address's payment credential, when one does, and
  no label when none does.
- required-signers-named: a required signer key hash carries the label of the
  overlay entity declaring that key hash, when one does.
- metadata-committed-by-body: metadata is shown as the transaction's only
  when the hash of the auxiliary data as carried equals the auxiliary data
  hash the body commits to. A mismatch, a body hash with no metadata carried,
  or metadata carried with no body hash is stated in one line naming the
  hashes, and the carried contents are not shown as the transaction's.
- metadata-terminal-safe: no metadata text can move the cursor, break a line
  or reorder text on the terminal (the existing `visible` rule applies).
- redeemers-shown-with-purpose: each redeemer shows its purpose and the item
  it points to (a spend redeemer the input reference, a reward redeemer the
  reward account, a mint redeemer the policy, others their index), its data
  rendered generically (constructors, maps, lists, integers, bytes as hex) and
  its execution units; one line says redeemers are shown as carried and are
  not checked against the body's script integrity hash.
- validity-interval-both-bounds: the lower and upper bounds are shown; an
  absent bound is stated as absent.
- absence-stated: each section (metadata, required signers, validity,
  reference inputs, collateral, redeemers) has a line even when empty, so an
  empty section cannot be confused with one not shown.
- view-from-decoded-transaction: every new row comes from the decoded
  transaction and the bundle's resolution, never from what the builder says.
- view-golden-is-what-sign-prints: the golden is the standard error of the
  `cwt` process `sign` on that bundle and package, up to the passphrase, with
  no real key.

## Non-goals

- Decoding datums or redeemers beyond what a package's blueprints type.
- Naming asset-flow input rows: that view is rendered by cardano-ledger-rdf,
  whose contract names output parties only. The names are carried by the
  rows this ticket adds.
- Checking redeemers against the script integrity hash (needs protocol
  parameters).
- Any change to the bundle format or the rule set package format; any change
  in another repository.

## Success

Tests red at 7ebd3a5 and green on the branch for each requirement, each with a
control; the golden of the view on the treasury bundle; CI green on the head.
