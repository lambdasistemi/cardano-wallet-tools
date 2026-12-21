# Spec — 112 `send`'s shortfall says how much sits in outputs the wallet does not spend

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/112. Class:
changes behaviour (the text of a refusal).

## Story

A controller's address held 522 tADA by the provider's count. Of that, 460.8
tADA sat in reference-script outputs and 2.3 in outputs holding tokens; only
59.1 was in plain outputs. A 78.5 tADA payment was refused as "short by", and
the person, who reads the provider's balance, could not see why. cwt has no
balance command. After this change, the refusal itself says where the
wallet's ada is: how much `send` can spend, and how much sits in outputs it
leaves alone, with the count of each.

## Requirements

- **holdings-reported** — when `send` refuses a payment as short (status 27),
  standard error also gives the wallet's ada and output count in each group:
  - plain outputs;
  - outputs holding tokens;
  - outputs carrying a reference script;
  - outputs carrying a datum (inline or hash) and no reference script.

  A group with no output is not printed. An output is in exactly one group,
  and the groups add up to everything at the address.
- **spendable-total** — the message names the total `send` can spend (plain
  outputs plus outputs holding tokens). It says that the outputs carrying a
  reference script or a datum are left alone.
- **figures-exact** — every figure is the exact sum of the outputs in its group,
  rendered as ada as the rest of the message renders it. A test pins each
  figure for a wallet holding outputs of every group, and an inverted control
  shows the test fails when one output moves between groups.
- **other-refusals-unchanged** — no other refusal, success output, JSON output
  or status changes. Existing goldens change only in the shortfall text, and
  each change is named.
- **one-source** — the grouping uses the same rule `send` uses to select (the
  rule of #116), so what the message calls spendable is what the selection
  may take.
- **docs** — docs/wallet.md shows a shortfall with the new lines, and says that
  the address's balance at a provider includes outputs `send` leaves alone.

## Decisions

- The grouping is a pure function next to `spendable` in Ledger/Payment.hs, built on it, so what the message calls spendable is exactly what the selection may take.
- It reads the same outputs `buildPayment` was given, not a second read of the chain, so the figures describe the outputs the payment was refused from.
- An output with both a reference script and a datum is counted with the reference scripts, so every output is in exactly one group.
- The tests never read expected figures back from the implementation: they sum the lovelace given to each fixture output. Each inverted control moves one output between two groups and must change those two lines.
- The documentation check takes the lines of a real run and requires them verbatim on the page, refusal and amount included, so the docs and the command cannot drift apart.
- The fixtures of outputs carrying a reference script or a datum moved to one shared test module, used by both send specs.

## Out of scope

A balance command; spending outputs left alone; any change to the selection
itself.
