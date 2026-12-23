# Spec — 83 what the signer reads right before the passphrase

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/83.
Parent: #95. Builds on #88 (the context layer) and #79 (names).
Class: changes behaviour (standard error, the prompt and the refusals of
`cwt sign`; the vault refusals every command shares).

## Story

A co-signer runs `cwt sign`. After the view, right above the prompt, they read
which rules were checked and whether the package's identity was pinned, the
address their vault is expected to hold and its place among the bundle's
signers, and a prompt that names the transaction, the network and the vault.

## The block

On standard error, after the view and the rule reports, last before the
prompt. Values are examples; the words outside them are the contract.

```text
before you sign:
  transaction: a9b369244d7cd1e2807db56e680d70fc508f0ecc81aec2a057b2600c3e5bdaf5
  network: Mainnet · real ADA
  rule set: internal-movement 0.1.0 sha256:5f56…, identity matched
  vault: keys/payment.age, identity work
  signing key: expected addr1v8… (signer.payer [mine]) [bundle signer 2], as your context layer records for this vault; only the opened vault proves it
  signing writes one witness file per transaction in witnesses and sends nothing
```

- **facts-above-the-prompt** — the block has these lines in this order: one
  `transaction:` line for each transaction, the network, the rules, the vault
  or key file, the signing key, what signing does. `, identity L` is there when
  `--vault-identity` chose one.
- **no-rules-warned** — with no package the rules line is
  `warning: no rules applied: no application rules were checked; to have them checked, stop and name the approved package with --rules`.
- **pin-state-said** — the rules line is the text of the view's `rule set:`
  line. With `identity not pinned` one more line follows:
  `compare that identity with the one its publisher gave you, or pin it with --rules-identity`.
  `bundle check` already says `no rules applied`, `identity matched` and
  `identity not pinned`: tested here, not written again.
- **expected-key-shown** — with a recorded address, the line above. Address,
  name and signer number are those `Ledger.Names` gives; no second spelling.
  With no package applied there are no names on the view (#79), so the address
  is `(unnamed)`; #89 changes that. A recorded address of the other kind of
  network (mainnet, test) than the bundle's is shown as recorded, followed by
  `, an address of another network with the same key`.
- **expected-is-never-proof** — a line written before the vault is open calls
  the address `expected` or says it is recorded, and never that it signs.
- **unknown-key-said** — with no record,
  `signing key: unknown until the vault is unlocked; it is then compared with the bundle's signers before anything is signed`.
  When the layer records this vault under other identities only, the line also
  names them and `--vault-identity`.
- **record-matched-exactly** — a record is the vault's when its absolute path
  is the one `cwt context vault` would write for the path given, by the same
  function, and its label is the one `--vault-identity` gave, absent matching
  absent only. Links are not followed. Anything else is unknown, not a guess.

## The checks

- **unlisted-expected-key-refused** — a recorded address whose payment key is
  not among the bundle's signers is refused before the view and before the
  passphrase source is touched:
  `No matching signer. No witness written. The address recorded for the vault PATH, ADDRESS (NAME), is not among the bundle's signers: check your role and the bundle with whoever sent it`.
  Keys are compared, not spellings: a recorded base address matches a listed
  enterprise address of the same payment key, and a script or a stake key of
  the same bytes matches nothing.
- **opened-key-is-the-expected-one** — after unlocking, first of all checks,
  the opened key is compared with the record of the path and label; when none
  was matched before, with the record of the path and the label the vault
  opened to. Another key is refused before any signature:
  `The vault opened to another key than expected. No witness written. Expected ADDRESS (NAME), as your context layer records; the vault PATH holds ADDRESS (NAME)`.
- **opened-key-checks-kept** — then the bundle's signers, then the keys the
  layer declares, then those of `--local-overlay`, as today. The refusal of a
  key that is not a signer begins
  `No matching signer. No witness written.` and keeps its address, key hash and
  the words `is not among the bundle's signers`.
- **plain-key-checked-first** — with `--signing-key` the key is read, and all
  these checks of it made, before the view. The block has `key file: PATH` and
  `signing key: ADDRESS (NAME) [bundle signer N]`, without `expected`. No
  passphrase is asked. Records are for vaults and are not used.
- Order of refusals: those of today up to the rules and the development
  variable; then the key file, or the vault file and the recorded address; then
  the witness paths; then the view.

## The prompt

- **prompt-names-what-is-signed** — on the terminal, for `sign` only:
  `Sign a9b36924… on Mainnet with payment.age? Enter its passphrase, or Ctrl-C to refuse: `.
  Eight hex digits of the identity; several transactions read
  `Sign 2 transactions, a9b36924…, 0a4f1bb9…, on Mainnet with …`. The networks
  are `Mainnet`, `Preprod`, `Preview` and `a development network (magic N)`.
  The vault is the last part of its path, then `, identity L` when one was
  chosen. It is written as UTF-8 whatever the locale, control and format
  characters replaced.
- **refusing-refuses** — Ctrl-C at the prompt ends the program with no witness
  and the terminal's echo restored.
- **descriptor-runs-say-the-same** — with `--passphrase-fd`, or the development
  variable, the same block is on standard error and nothing is asked.

## Opening a vault, in every command

- **not-a-vault-before-asking** — a file whose header is not that of an age
  file sealed with one passphrase, and a vault whose work factor is above the
  limit, are refused before a passphrase is asked for or read:
  `not a vault: PATH does not have the header of an age file sealed with a passphrase` and
  `cannot open the vault PATH: its scrypt work factor is N, above the limit of 18`.
- **one-cause-each** — after the passphrase:
  `cannot open the vault PATH: the passphrase does not open it`,
  `cannot open the vault PATH: the passphrase is right and the file is damaged`,
  `cannot open the vault PATH: it holds no payment signing key this program reads`.
  When an identity of the vault was taken, chosen with `--vault-identity` or the
  only one, and it is that identity that holds none, the refusal is
  ``vault identity `L` holds no payment signing key this program reads``, and
  nothing is said of the vault as a whole.
  The second is said only when the file key was unwrapped. A damaged passphrase
  stanza cannot be told from a wrong passphrase and gets the first, which is
  true of both. This replaces the one refusal of specs/19-vault-v1.
- **no-witness-said** — in `sign`, every refusal from reading the key or the
  passphrase says `no witness written`, and there is none.
- **other-commands-kept** — `sign-tx`, `send`, `address`, `local-overlay`,
  `create`, `seal` and `submit` keep their prompts and output; only the vault
  refusals above change for those that open a vault.

## Around it

- **order-on-a-terminal** — on a pseudo terminal: block, prompt, passphrase
  read, comparison, `signing with`, signature.
- **statuses-and-machine-rows-kept** — exit statuses, standard output, the
  view and its machine rows are byte for byte those of the base.
- **nothing-secret-printed** — no passphrase, signing key or anything derived
  from them but the public key, its hash and address is written anywhere.
- **docs-tell-the-session** — docs/bundle.md shows the session and each
  refusal, docs/context.md says the record is compared, both checked against
  the program; docs/wallet.md and help regenerated.

## Not taken

A confirmation step, or a flag that silences the warning. The recap of
recipients and totals (the view opens with them, #81). 80 columns (#84).
Repeated refusals (#86). Names without a package (#89). Hardware keys. Records
for `sign-tx` and `send`. Formats.
