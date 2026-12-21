# Spec — 82 `bundle check` takes the signer's own overlay

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/82. Class:
changes behaviour (a new option of `bundle check`). Base: main after #78
(cardano-ledger-rdf v0.6.6.0).

## Story

One rule set package serves every signer of an application, so it names no
payer, and the signer's own overlay names the payer. Today `bundle check`
cannot take that overlay. It reports the honest change output as an output to
a stranger and exits 22, so the only way to check a bundle against such a
package is to start `sign`. With this change,
`cwt bundle check --rules DIR --local-overlay FILE BUNDLE` joins the overlay as
`sign` does, and the honest bundle passes before anyone opens a key.

## Requirements

- **overlay-joined**: `bundle check` takes `--local-overlay FILE`,
  `CWT_LOCAL_OVERLAY` and the `local-overlay` configuration key, as `sign`
  does. It joins the overlay's statements to the package before the rules run,
  exactly as `sign` does. The option without a rule set package is refused as a
  usage error, with the line `sign` gives, before anything is read.
- **overlay-line**: `bundle check` prints the line
  `local overlay: <path> sha256:<64 hex>` on standard error, after the
  `rule set:` line, whatever the bundle's outcome.
- **add-only-and-malformed**: an overlay that redefines a term of the package,
  or that is malformed, is refused before the bundle is read. The refusal line
  is the same as `sign`'s, and the status is `bundle check`'s refusal status,
  22.
- **declared-keys-shown**: `bundle check` opens no key. For each payment key
  the overlay declares, it prints one line on standard error, naming the hex
  and the labels:
  `local overlay: the payment key <hex> (<labels>) is checked when signing`.
  It does not refuse on them; `sign` still refuses a key that is not the
  signer's (A-033).
- **issue-reproduction**: the cardano-keri package
  `rules-packages/other-steps` at commit 02dd5083 is copied into the test
  fixtures, with that commit recorded beside it. A bundle of its honest
  `nothing-but-payments` example:
  - exits 22 with the stranger-output line without the overlay;
  - exits 0 with `examples/payer.local-overlay.ttl`.

  The bundle of its `stranger-output` example still exits 22 with the overlay.
- **rest-unchanged**: `bundle check` without the option gives byte-identical
  output and status, and `sign` is unchanged.
- **docs**: the help and the docs of `bundle check` list the option. One line in
  each says that the payment keys the overlay declares are shown and are
  checked when signing (A-033). The Local overlay section of docs/bundle.md
  names `bundle check`, with its line and its refusal.

## Decisions

- **Declared payment keys (A-033):** `bundle check` opens no key. It prints each declared key with its labels, says the key is checked when signing, and does not refuse on it. `sign` still refuses a foreign key.
- **Refusal lines:** `bundle check` prints all of its failures without the `cwt: ` prefix, and `sign` prefixes all of its refusals. The overlay refusals therefore carry the same text in each command's own form, and the tests compare both whole lines.
- **Reuse:** the join, the overlay line, both refusals and the key listing reuse the functions `sign` uses. `sign` is unchanged.
- **Fixture:** cardano-keri `rules-packages/other-steps` is copied at 02dd5083 into test/fixtures/rules/cardano-keri, and its provenance is recorded there.
- **History:** a build fix for -Werror (name shadowing in the spec) was folded into the commit that needed it before the push, so every commit builds. The map is in the decision record.

## Out of scope

A key setting on `bundle check`, and any change to `sign`.
