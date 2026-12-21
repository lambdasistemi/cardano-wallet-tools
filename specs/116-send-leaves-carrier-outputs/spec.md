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

## Out of scope

What the shortfall message says about outputs left alone (#112); any balance
command; spending such outputs on purpose.
