# Functions model (#29)

New or changed signatures only. Names are binding; argument order and
exact types are the commit owner's within these shapes.

| function | arguments | result | constraints |
|---|---|---|---|
| `selectPayment` (core) | `strategy`, `outputMinimum`, `feeFor`, `changeMinimum`, `recipients`, `candidates` | `Either Shortfall SelectionResult` | pure; deterministic; the lovelace-only selection is its special case |
| `buildPayment` (ledger) | `protocolParameters`, `walletAddress`, `walletOutputs`, `recipients` | `Either PaymentRefusal Payment` | pure; minimum ada via `getMinCoinTxOut`; fee via the ledger's estimate with one key witness, iterated to a fixpoint |
| `paymentSummary` (ledger) | `payment` | summary lines (`[Text]`) | the same lines the terminal shows and the bundle's effects carry |
| `runSend` (wallet) | `chainBackend`, shared settings, send settings | `IO ExitCode` | reads only through `chainBackend`; network agreement before building; summary and confirmation before signing or writing a bundle |
