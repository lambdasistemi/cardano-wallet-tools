# Spec — 101 sign checks the opened key against the signers before signing

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/101.
Parent: #95. Narrow slice of finding 20 of the 0.9.1 co-signer review.
Class: changes behaviour (when `sign` refuses an unlisted key, and what it
prints on standard error).

## Story

A co-signer runs `cwt sign` with a key that is not one of the bundle's
signers. Today, after the key is opened, `sign` prints `signing with …`,
signs every transaction, and only then refuses, naming the key by its hash
alone. After this change, as soon as the key is opened and before anything
is signed or announced, `sign` compares the key with the bundle's signers and
refuses an unlisted key naming its address and key hash, saying that no
witness was written.

## Requirements

- **unlisted-key-refused-before-signing** — with a key that is not among the
  bundle's signers (vault and plaintext key file alike), `sign`:
  - prints no `signing with …` line and computes no signature;
  - prints one refusal on standard error that names the key's address and
    its key hash, keeps the words `is not among the bundle's signers`, and
    says `no witness written`;
  - exits 25, prints nothing on standard output, and leaves the witness
    directory as it was (no file added, none changed).
  The view shown before the passphrase is unchanged.
- **listed-key-still-signs** (control) — with a listed key (vault and
  plaintext key file), `sign` behaves as on `origin/main`: the view, then
  `signing with …`, one witness per transaction, the paths on standard output,
  exit 0.
- **final-witness-check-stays** — the check in `bundleWitnesses` that the key
  of every witness is the payment key of a listed signer stays, and still
  refuses on its own when reached with an unlisted signer.
- **membership-spans-the-bundle** — in a bundle of several transactions, a
  listed key signs every transaction, including one whose body does not
  require it; an unlisted key signs none and no file is written for any.
- **own-overlay-does-not-hide-it** — finding 20's run: an unlisted key with
  `--local-overlay` naming that same key gets the same refusal.
- **docs-quote-refusal** — docs/bundle.md, section "Signing a bundle", says
  the key is compared with the signers right after it is opened and before
  anything is signed, and quotes the refusal line as the binary prints it.
- **exit-statuses-unchanged** — 25 for every `sign` refusal, 0 for success;
  standard output unchanged.

## Decisions

- **Signers list.** A bundle has one `signers` list for all its transactions;
  "listed" means the key's hash is the payment key hash of one of those
  addresses, exactly the set the final witness check uses. A transaction's
  required signers do not narrow it: a listed key that one body does not
  require still signs that body (unchanged behaviour, now tested). The
  bundle checks already refuse a body requiring a key no listed address
  covers.
- **Address named.** The key's enterprise address on the bundle's network
  (`networkMagic`), the same text `cwt address --network-magic <bundle
  magic>` prints for that key.
- **Order after unlock.** The membership comparison is the first step after
  the key is opened: before the local-overlay payer check, before `signing
  with …`, before any signature.
- **Where.** Standard error only. Standard output and exit statuses
  unchanged (conventions of #100, PR #109).
- **Not taken.** Key identity before the passphrase (#83); role proof and
  provenance (#79); wording of other refusals (#86); the `sign-tx` path
  (#47); any change to the bundle, witness or rule set formats.

## Model

- Modules: the comparison lives where the key is known and the bundle is
  decoded; the ledger module `Cardano.Wallet.Tools.Ledger.SignBundle` owns
  the refusal type and its rendering; the wallet command
  `Cardano.Wallet.Tools.Wallet.Command.Sign` orders the steps. No new
  dependency direction.
- Data: `SignRefusal`'s not-a-signer case carries what the refusal must
  name (address and key hash). No format change.
- Functions: one function that, given the bundle and the opened key's
  verification key, answers listed or the refusal; `bundleWitnesses` keeps
  its signature and its own check.
