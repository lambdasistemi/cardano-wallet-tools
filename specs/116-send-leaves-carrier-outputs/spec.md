# Spec — 116 `send` never spends an output carrying a reference script or a datum

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/116. Class:
changes behaviour (what `send` selects).

## Story

`cwt send` takes every unspent output at the wallet's address as a coin. An
output carrying a reference script or a datum is selected like a plain one, so
an ordinary payment from a controller's address can spend a deployed reference
script, or an output whose datum something else reads. Measured: datum outputs
were spent on the devnet, and reference-script outputs were selected and
signed. After this change, `send` spends plain outputs and outputs holding
tokens only.

## Requirements

- **carriers-never-selected** — `send` never selects an output that carries a
  reference script (native or Plutus), an inline datum or a datum hash, at any
  amount. The test suite's fake provider and the devnet acceptance both show
  this through the real command.
- **refused-when-only-carriers-cover** — a payment that only such outputs could
  cover is refused with status 27, with nothing signed, sent or written. The
  signer is never asked.
- **plain-and-tokens-unchanged** — plain outputs and outputs holding tokens
  are selected as today. A payment is exact: the recipient gets what was asked,
  and the change returns the rest, including any token, with its identity and
  quantity.
- **bundle-unchanged** — a bundle written with `--bundle` for an external
  signer never names such an output either. It obeys the same rule as a
  payment `send` signs itself.
- **docs** — the help of `send` and docs/wallet.md say which outputs `send`
  spends and which it leaves alone.

## Decisions

- The filter sits in `buildPayment`, where the candidates of the selection are made, so a payment `send` signs and a bundle for an external signer obey the same rule through one place.
- An output is spendable when it carries no reference script and no datum, neither inline nor by hash. Its amount and tokens play no part.
- A payment that only such outputs could cover is a shortfall of the spendable outputs: status 27, refused before the signer is reached.
- The signer is handed to the command through a new export, `runSendWith`; `runSend` keeps its signature and is `runSendWith` with the signer made from the key, so existing callers do not change.
- A token held only in outputs `send` leaves alone is reported as missing "in outputs it can spend", because the wallet does hold it. What else the shortfall says about those outputs is #112.

## Out of scope

What the shortfall message says about outputs left alone (#112); any balance
command; spending such outputs on purpose.
