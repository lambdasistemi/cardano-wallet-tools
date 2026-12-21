# Spec — 57 a signer's own overlay beside a pinned rule set package

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/57. Class:
changes behaviour (a new option of `cwt sign`, a new command). Design:
option A, with the payer bound to the signer's own keys.

## Story

A cardano-keri user pins the package their deployment publishes, the same
identity for every user. With one cwt command they write a local overlay from
their own signing key, naming their payment key as the payer. Then they sign
with `cwt sign BUNDLE --rules PACKAGE --rules-identity ID --local-overlay FILE`.
The package's rules see the payer the local overlay declares. The view says
which names come from the local overlay, and an overlay that would let someone
else's address pass as the signer's is refused.

## Requirements

- **identity-unchanged** — the package is pinned and checked exactly as today.
  The local overlay file is not part of its identity, and adding, removing or
  editing the local overlay never changes the identity `cwt` computes or
  accepts.
- **local-overlay-joins-graph** — the local overlay's triples join the graph the
  rules run over, as the package overlay's do. A package rule that names the
  payer (cardano-keri's "nothing but payments" shape: an output at a credential
  the overlay names neither as the payer nor as the application script) passes
  on an honest transaction when only the local overlay declares the payer, and
  reports the same transaction without the local overlay.
- **local-overlay-shown** — the signer view prints one line with the local
  overlay's path and its sha256, before any passphrase, and every name the view
  takes from the local overlay is marked as local. Without `--local-overlay`,
  the view is byte-identical to today's. The view is written to stderr, and when the
  passphrase is read, everything written to stderr so far is exactly the whole
  view (byte for byte, final newline included).
- **add-only** — a local overlay triple whose subject is a term the package
  defines (in its overlay, its rules or the vocabulary), or that gives such a
  term another type, is refused. The refusal names the triple and the file, and
  it comes before any other check the triple would also fail.
  Control: the valid overlay is accepted.
- **payer-is-signer** — every payment-key identifier the local overlay declares,
  whatever its subject (a `urn:cardano:id:` IRI, another IRI or a blank node),
  must be the key hash of a key the signing command uses (the vault identity or
  the `--signing-key` file). Otherwise the command is refused, naming the
  declaration, and no witness is written. Control: the overlay written for the
  signing key is accepted. A changed key hash is refused for that reason, not
  for any other.
- **overlay-command** — one cwt command writes the local overlay from the
  signer's own key: the payer entity with its payment key hash, and the address
  for `--network-magic`. It takes the key as `cwt address` does, and its output
  is accepted by `cwt sign` for that key. It follows cwt's help style
  (cli-user-first): the normal path first, and a help page no longer than
  `cwt address --help` (both tested against a fixed 42 lines, the size the shared
  key settings give today; one screen for every key-taking command is cwt #71). The commit owner
  names it and records the name in decisions.md (for example
  `cwt rules local-overlay`).
- **same-names-as-package-overlay** — the overlay the command writes uses the
  label and the identifier form the package's rules already match, as
  cardano-keri's package overlay does (`signer.payer`, `PaymentKey`).
  Provenance is recorded from the cardano-keri registry's package.
- **docs** — docs/bundle.md documents `--local-overlay`, the command, the two
  refusals and the marking in the view, with an example generated or checked by
  a test.

## Out of scope

`cwt bundle check` with a local overlay (it holds no signing key, so the
payer-is-signer refusal cannot apply). A pin for the local overlay (option B).
Any change to cardano-ledger-rdf.
