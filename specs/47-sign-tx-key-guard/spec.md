# Spec: `sign-tx` signs only with the key the operator meant (#47)

Class: **changes behaviour** (new refusals, new options, a breaking default).
Topology: OWNER (commit owner + persistent auditor), one slice.

## User story

As a treasury signer, I run
`cwt sign-tx --expected-key-hash <hash> … < tx.hex > signed.hex` and observe a
refusal when the key I opened is not that hash, or when nothing in the
transaction shows the key has a role in it. When I mean to sign anyway, I say
so on the command line.

## Evidence available to `sign-tx`

`sign-tx` reads one transaction on stdin and nothing else. From it, the key's
role can be proved in one way only: the key hash is among the transaction
body's **required signers**.

Proving that the key is the payment key of a **spent or collateral input**
needs the outputs those inputs spend (as `submit` uses them,
`ledger/Cardano/Wallet/Tools/Ledger/Submit.hs:168–206`). The transaction carries
only references to them. `sign-tx` gets no resolved outputs (no bundle, no
chain query: it stays offline), so **input ownership is unknown** to it and is
treated exactly as an unknown role. A future source of resolved outputs is a
separate decision (non-goal below); bundle signing (`cwt sign`) already has it.

## Decision table

"Hash" is the 28-byte key hash of the verification key `sign-tx` opened
(plaintext key file, plaintext extended key, or vault identity, after unlock).
"Allow" is the override flag `--allow-unlisted-key`.

| # | `--expected-key-hash` | key's role in the transaction | `--allow-unlisted-key` | outcome | evidence source |
|---|---|---|---|---|---|
| 1 | given, ≠ hash | any | any | **refused** | the opened key vs the flag |
| 2 | given, = hash | required signer | any | signed | flag (identity) + body required signers (role) |
| 3 | given, = hash | not a required signer (input owner or unknown) | absent | **refused** | body required signers; inputs unresolved |
| 4 | given, = hash | not a required signer (input owner or unknown) | present | signed, with a notice | as 3, plus the operator's acknowledgement |
| 5 | absent | required signer | any | signed | body required signers |
| 6 | absent | not a required signer (input owner or unknown) | absent | **refused** | body required signers; inputs unresolved |
| 7 | absent | not a required signer (input owner or unknown) | present | signed, with a notice | operator's acknowledgement |

Every row holds the same for a plaintext key and a vault key, and for `cwt`
and a mounted host.

"Proven input owner" has no row of its own: `sign-tx` cannot prove it (see
above), so it falls in rows 3, 4, 6, 7. A matching hash (rows 2–4) is identity
evidence only, never role evidence.

## Requirements

- **mismatched-expected-hash-refused**: with `--expected-key-hash H` and an
  opened key whose hash is not `H`, `sign-tx` refuses (row 1), whatever else
  is given, including `--allow-unlisted-key`.
- **unproven-role-refused**: when the opened key's hash is not among the
  body's required signers and `--allow-unlisted-key` is absent, `sign-tx`
  refuses (rows 3, 6), also when the expected hash matches.
- **required-signer-signs**: when the key's hash is among the required
  signers and no expected hash contradicts it, the output is the signed
  transaction exactly as before this change (rows 2, 5): the committed golden
  outputs of `test/Cardano/Wallet/Tools/Wallet/CorpusSpec.hs:40–85` are
  unchanged for both the plaintext and the vault key.
- **acknowledged-unproven-role-signs**: with `--allow-unlisted-key`, a key that
  is not a required signer signs (rows 4, 7), and standard error carries one
  line saying the key is not a required signer of the transaction and was used
  because of `--allow-unlisted-key`.
- **refusal-shape**: every refusal above exits 21, writes nothing to stdout,
  and writes one line to standard error naming the opened key's hash and the
  reason (the expected hash for row 1; "not a required signer" and the
  override flag's name for rows 3, 6). The transaction is not altered and no
  witness is made.
- **announce-only-what-happens**: the line `signing with …` is written only
  when a witness is made; a refusal by the guard (rows 1, 3, 6) does not
  announce signing. Input that cannot be read (stdin not hex, no transaction
  body) keeps the existing order: announced, then refused.
- **expected-hash-syntax**: `--expected-key-hash` takes 56 hexadecimal
  characters (28 bytes, either case). Anything else is a usage error with the
  parser's usage status, before any key, passphrase or stdin is read.
- **override-only-on-the-command-line**: `--allow-unlisted-key` and
  `--expected-key-hash` are command-line flags only: no environment variable
  and no configuration-file key sets them, so a configuration cannot silently
  switch the guard off.
- **mounted-host-parity**: a mounted host's `sign-tx` takes the same two
  flags and gives the same outcomes (`MountSpec`).
- **help-and-docs**: `sign-tx --help` lists both flags with descriptions, the
  normal route first, and states the default refusal of an unlisted key; the
  wallet page the help links to (`docs/wallet.md`) gives an invocation with
  `--expected-key-hash` and says that the default changed. The help snapshot
  and the page are regenerated from the program.

## Breaking change

Before this change `sign-tx` signed any transaction with any key. After it, a
transaction whose required signers do not include the key is refused unless
`--allow-unlisted-key` is given. Callers that sign ordinary payment
transactions (no required signers) must add the flag or list the key as a
required signer. The PR body, the docs and the commit (`feat!` with a
`BREAKING CHANGE:` footer) say so.

## Non-goals

- `cwt sign` (bundle signing): it already checks signers.
- A source of resolved outputs for `sign-tx` (a file or a chain query), which
  would make "proven input owner" a row of its own.
- Key hashes in bech32 (`addr_vkh…`) form.
- Any change to the bundle, witness or rule-set formats.
