# Spec — 79 every address and key on the signer view carries a name and its provenance

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/79.
Parent: #95. Findings 5, 6, 10, 21 and 24 of the 0.9.1 co-signer review.
Class: changes behaviour (the text `cwt sign` prints on standard error).

## Story

A co-signer reads the view of `cwt sign` before the passphrase. Beside every
address and key hash they see who it is and who says so: a name of the rule
set package, a name of their own keys file marked `[mine]`, or `unnamed`. They
see which keys are in the bundle's signer list, and that the fee input, the
change and the collateral belong to the same one of them. Once the vault is
open, the program says which entry of the list its key is.

## The view

The treasury bundle, the internal-movement package, and an own keys file (the
one `cwt local-overlay` writes) for the key of the third listed signer. Long
values are cut here with `…`; the program never cuts them:

```text
network: Mainnet · real ADA
rule set: amaru-treasury-internal-movement 0.1.0 sha256:5f568da4…, identity not pinned
local overlay: own.ttl sha256:…
names: from the rule set package, or from your local overlay when marked [mine]; unnamed: neither names it
bundle signers listed: 3
  1: addr1vx9aqvs… (unnamed)
  2: addr1v8e6ke9… (unnamed)
  3: addr1v8u9wla… (signer.payer [mine])
transaction 1 of 1: a9b36924…
  net flow by owner:
    -409,100.000000 ADA  network_compliance treasury
    …
    -1.447789 ADA  signer.payer [mine] [bundle signer 3] (fee payer)
  …
  output 0: addr1xyezq8… (network_compliance treasury) 50.020509 ADA, 1 asset
  output 2: addr1q8u9wl… (signer.payer [mine]) [bundle signer 3] 399,986.867350 ADA, 0 assets
  required signers: 2
    8bd03209… (unnamed) [bundle signer 1]
    f3ab64b0… (unnamed) [bundle signer 2]
  inputs: 11
    862968f6…#1 addr1q8u9wl… (signer.payer [mine]) [bundle signer 3] 399,988.315139 ADA, 0 assets
  collateral return: addr1q8u9wl… (signer.payer [mine]) [bundle signer 3] 399,986.143455 ADA, 0 assets
  reference inputs: 4 (read, not spent)
    11ace24a…#0 addr1w9d8x5… (unnamed) 2.000000 ADA, 1 asset
  withdrawals: 1
    stake17xny6x… (unnamed) 0.000000 ADA
  redeemers: 11 (…)
    reward stake17xny6x… (unnamed): [] (mem …, steps …)
```

Without the own keys file the same rows read `(unnamed) [bundle signer 3]`, and
the fee payer's line `addr1q8u9wl… (unnamed) [bundle signer 3] (fee payer)`.
With no rule set the names line is
`names: none, no rule set package is applied; every address and key is unnamed`.
After the vault is opened:
`cwt: signing with vault <path>, no identity, bundle signer 3`.
The words, brackets and order above are the contract.

## Requirements

- **one-name-rendering** — one lookup and one rendering give the name and its
  provenance on every row a person reads, the net flow included: the
  package's labels, then the own keys file's labels each followed by
  ` [mine]`, each group in alphabetical order, joined by `, `; or `unnamed`.
  After an address, a key hash or a credential it is in parentheses.
- **nothing-bare** — on every row a person reads, each address, stake
  address, Byron address, key hash, pool id and credential (key or script) is
  followed by its name in parentheses: net flow owners, bundle signers,
  outputs, inputs and collateral, collateral return, reference inputs, inputs
  at Byron addresses, required signers, certificates, withdrawals, voters
  and the reward account a redeemer points at, with or without a rule set.
  Out of it: the text of metadata, datums and redeemer data, which are the
  transaction's own bytes; policy ids and token ids; the scripts an output or
  the witness set carries, which name a program and not an owner: they keep
  their label when named, through the same rendering, and nothing otherwise.
- **mine-means-the-own-keys-file** — `[mine]` marks a name the file given by
  `--local-overlay` gives, and only that. It is decided by which file the
  label was read from, not by the text of the label. An own keys file that
  names an identifier the package declares still names it.
- **marks-cannot-be-forged** — square brackets on these rows are the
  program's. A `[` or `]` inside a label of either file is shown as `(` or
  `)`, so that no label reads `[mine]` or `[bundle signer 1]`. The control
  and format characters of a label are replaced as before, the tab too, on
  every one of these rows. A label with nothing visible in it is no name.
- **an-address-is-no-name** — a label that is itself an address whose payment
  credential is the one it labels (as `cwt local-overlay` writes) is not
  shown as a name. When the own keys file gives a key no other, the name is
  `[mine]` alone, and `X, [mine]` when the package names the key `X`; when only
  the package has such a label, `unnamed`.
- **names-only-from-the-two-files** — metadata, `effects`, `command` and any
  other text of the bundle give no name: a bundle that claims owners there
  shows the same names, and an address only they mention is `unnamed`.
- **names-say-their-source** — the `names:` line, one of the two texts above,
  comes after the rule set and local overlay lines.
- **bundle-signers-listed** — the bundle's signer list is shown once, before
  the transactions, numbered from 1 in the order of the file.
- **required-signers-paired** — each required signer hash is followed by
  `[bundle signer N]`, N its place in the list, or
  `[not in the bundle's signer list]`. A key listed more than once shows
  every place, `[bundle signer 1, 3]`. No threshold and no role is stated.
- **same-owner-recognisable** — `[bundle signer N]` also follows the name of
  every address and owner whose payment key is that of the N-th listed
  signer, so the fee input, the change, the collateral and its return of one
  signer carry the same name and the same mark. A script or stake credential
  of the same bytes has no mark.
- **reference-inputs-are-read** — the head of a non-empty reference inputs
  section says `(read, not spent)`.
- **signing-key-says-its-entry** — after the vault is opened, `sign` says
  which entry of the list the key is, on the line that names the signer. No
  line before the passphrase says or implies which key the vault or key file
  holds. `sign-tx` and `send` print what they printed.
- **machine-rows-unchanged** (control) — the tab-separated rows are
  byte-for-byte those of `origin/main`, `[local]` included; so are exit
  statuses, standard output, refusals and what the rules see.
- **output-names-kept** (control, met on main by #124) — `output N:` rows
  carry the label of the machine rows.
- **treasury-and-vendor-pinned** — golden views of both bundles, each with and
  without an own keys file. An own keys file needs a package, so the vendor
  bundle with one is shown under a test package that lets it pass.
- **docs-describe-names** — docs/bundle.md says where names come from, what
  the marks mean and what they do not prove: a name is the claim of the file
  it comes from; it covers the payment credential and not the stake part of
  an address; the signer list is the bundle's own claim; letters that look
  alike are not detected. It drops ` [local]` for the rows a person reads.

## Not taken

The expected key before the passphrase (#83). 80 columns (#84). Refusal
wording (#86). Names for other people's addresses (#89). `bundle check`: it
prints none of these rows; its line on the keys an overlay declares stays.
The text of rule results. The bundle, package and witness formats.
