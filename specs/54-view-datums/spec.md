# Spec — 54 the signer view shows each output's datum

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/54. Class:
changes behaviour (what `cwt sign` and `cwt bundle check` print before the
passphrase).

## Story

A signer runs `cwt sign BUNDLE --rules PACKAGE` and, before any passphrase, sees
under each output (and under the collateral return) its datum: an inline datum's
contents, or the hash of a datum given by hash, with the datum's named fields
when the package has a blueprint for the script at that output's address.

## Requirements

- **inline-datum-raw** — an output with an inline datum, at an address whose
  script the package has no blueprint for (or at a key address, or with no
  package), shows the datum as raw plutus data, in the notation the redeemers
  already use (`Constr n [...]`, integers in decimal, bytes in hex).
- **inline-datum-typed** — an output with an inline datum at a script address the
  package's `blueprints` cover shows the datum as the library decodes it by the
  blueprint: its field names and typed values (integer, bytes hex, nested
  constructor, list, map) in the library's order, with the constructor index
  taken from the datum (`Constr n`), no constructor title; a datum that does not match the blueprint is shown raw with one
  line saying it does not match.
- **datum-hash-shown** — an output with a datum by hash shows the hash; when the
  transaction's witness set carries that datum, it is shown as for an inline one,
  marked as taken from the witnesses.
- **no-datum-stated** — an output with no datum shows nothing extra (existing
  lines unchanged); the view's other sections are byte-identical on bundles with
  no datum (existing goldens unchanged).
- **terminal-safe** — no datum text reaches the terminal with control or format
  characters (bytes are hex; a typed text field passes through the view's
  `visible` filter).
- **docs** — docs/bundle.md (the view section) describes the datum lines.

## Acceptance evidence

A golden of the view on a bundle whose outputs cover: inline datum typed by a
package blueprint, inline datum raw, datum by hash (with and without the datum in
the witnesses), no datum. A cardano-keri registration booking (an output holding
a refund address, deadline, deposit and tip in its datum) is the preferred real
example when one can be built in the test support; provenance recorded.

## Out of scope

Redeemers typed (#56); reference/witness scripts (#55).
