# Spec — 81 the signer view opens with who loses and who gains what

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/81.
Parent: #95. Findings 3, 4, 8, 9, 12, 13 and 23 of the 0.9.1 co-signer review.
Class: changes behaviour (the text `cwt sign` prints on standard error
before it asks for the passphrase).

## Story

A co-signer runs `cwt sign` on a bundle. Before any detail line they read
the network by name and, for each transaction, who loses and who gains what
in ADA and tokens, and until when the transaction is valid as a UTC date.

## The first lines

The treasury bundle under the internal-movement package opens with (long
addresses and ids are cut here with `…`; the program never cuts them):

```text
network: Mainnet · real ADA
rule set: amaru-treasury-internal-movement 0.1.0 sha256:5f568da4…, identity not pinned
transaction 1 of 1: a9b36924…
  net flow by owner:
    -409,100.000000 ADA  network_compliance treasury
      ADA: spends 409,150.020509, receives 50.020509
      token c48cbb3d….0014df105553444d "USDM": no net change (spends 4,998,542,293 units, receives 4,998,542,293 units)
    +409,100.000000 ADA  core_development treasury
    -1.447789 ADA  addr1q8u9wlaa… (fee payer)
      ADA: spends 399,988.315139, receives 399,986.867350
    token names are as the token writes them and units are raw: neither the name nor a decimal scale is verified
  valid from: any time
  valid until: before 2026-12-25 21:44:50 UTC (slot 206668799, exclusive)
  fee 1.447789 ADA
```

The vendor bundle, with no rule set, has an owner line
`-1.189560 ADA  <treasury address>` with `-18,750,000,000 units` of the token,
with the quantities it spends and receives, under it, `+1.189560 ADA  <payee address>` with `+18,750,000,000 units`, and
`-0.516750 ADA  <address> (fee payer)`. The layout above (indentation, the
two spaces, the words) is the contract.

## Requirements

- **network-named-first** — the first line of the view is
  `network: Mainnet · real ADA` for magic 764824073 only,
  `network: Preprod` for 1, `network: Preview` for 2,
  `network: Development network (magic N)` for every other N.
- **view-survives-any-locale** — under `LC_ALL=C` the view is printed whole
  and `sign` ends as it does under a UTF-8 locale. On the base any
  character outside ASCII in the view kills the program there, and the
  network line now always has one on mainnet.
- **net-flow-first** — right after each `transaction n of m:` line comes the
  `net flow by owner:` block, computed from the decoded body and the resolved
  inputs only. No figure or name comes from the bundle's `effects`, `command`
  or metadata.
- **one-line-per-owner** — an owner is a payment credential (a Byron
  address is its own owner). A named owner shows the overlay's labels, own
  keys with their `[local]` mark; an unnamed one its whole address. An owner
  that appears under more than one address in the transaction says
  `(N addresses)` after its name, and an unnamed one shows the first of them.
  Order, of owners and of their addresses: first appearance in the inputs,
  then the withdrawals, then the outputs; the fee payer comes last.
- **owner-amounts** — net ADA signed `+` or `-` (ASCII), thousands separated
  by commas, six decimals; an owner that neither gains nor loses ADA says
  `no net change in ADA`. When an owner both spends and receives ADA, one
  line gives both amounts, the fee payer included. Each token the owner spends or receives has one
  line: its whole asset id, its name in quotes when it is printable ASCII
  (after a valid CIP-67 label, which is not shown), and its signed raw
  quantity in units, or `no net change`; an owner that both spends and
  receives the token has both amounts on that line. A quote or a backslash in
  a name is escaped with a backslash; an asset with an empty name keeps the
  dot after its policy id, as in the machine rows.
- **fee-payer** — `(fee payer)` marks the one owner whose net ADA is
  exactly minus the fee and whose tokens do not change. With none, or more
  than one, no line has the mark.
- **flow-accounts-for-everything** — withdrawals leave a reward account,
  which is an owner line of its own (`rewards of <label or stake address>`;
  a withdrawal of zero has none). Deposits the body states are a line
  `+N ADA  deposits held by the ledger`, refunds it states
  `-N ADA  deposits returned by the ledger`. Mint and burn have a line per
  token, `minted` or `burned`. The ADA of the lines sums to minus the fee and
  the donation, and each token to its mint.
- **unbalanced-is-said** — when the ADA of inputs, withdrawals and refunds
  less outputs, fee, donation and stated deposits is not zero, one line
  gives the difference: as deposits or refunds the transaction does not
  state, when it has a certificate that can hide one; as
  `does not balance: … the ledger would refuse it` otherwise. The same for a
  token whose lines do not sum to its mint. The difference is never folded
  into an owner's line.
- **no-partial-flow** — when any spending input is unresolved (every
  version 1 bundle), the block is one line,
  `  net flow by owner: cannot be computed, the bundle does not carry the outputs this transaction spends`
  (a version 1 bundle even for a transaction without inputs),
  and no amount is shown as a net.
- **deadline-as-date** — after the block, `valid from:` and `valid until:`
  replace `invalid before:` and `invalid hereafter:`. Bounds are shown as
  above; without one, `any time` and `no deadline`. The upper bound says
  `before` and `exclusive`. On a network that is not mainnet, preprod or
  preview: `slot N (exclusive; the date cannot be established offline on a
  development network)`. No clock is read.
- **slots-to-utc** — a fixed conversion: mainnet slot 4492800 is
  2020-07-29T21:44:51Z, preprod slot 86400 is 2022-06-21T00:00:00Z, preview
  slot 0 is 2022-10-25T00:00:00Z, one second a slot from there; earlier
  slots of mainnet and preprod are Byron slots of 20 seconds from
  2017-09-23T21:44:51Z and 2022-06-01T00:00:00Z.
- **amounts-in-ada** — every row a person reads (fee, donation, outputs,
  inputs, total collateral, collateral return, reference inputs, deposits,
  refunds, withdrawals, inputs at Byron addresses) shows ADA in the same
  form. Text a rule set package writes in its own messages is not changed.
- **machine-rows-unchanged** (control) — the tab-separated rows are
  byte-for-byte those of `origin/main`, raw lovelace included. So are exit
  statuses and standard output.
- **treasury-and-vendor-pinned** — golden files over both bundles, written
  by the program and checked against figures the test computes from the
  ledger's decoding.
- **docs-describe-first-lines** — docs/bundle.md describes the lines, what
  they are computed from, what they do not prove (names, decimals, the slot
  length staying one second, scripts that fail and take the collateral
  instead), and no longer says the view adds up no balance.

## Not taken

Provenance marks (#79). Prompt, key identity, whether the network was
matched or taken from the file (#83). Refusal wording (#86). 80 columns
(#84). Time left and "expired". Decimal scales. `bundle check` output. The
bundle, rule set and witness formats.
