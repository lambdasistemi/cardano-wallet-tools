# Spec — 111 a payment that landed is not reported as unknown because one read failed

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/111. Class:
changes behaviour (the wait for a sent transaction, in `send` and `submit`).

## Story

After the provider accepts a transaction, `send` and `submit` read the chain
until they see it, within `--confirm-timeout`. Today the first failed read
stops the run with status 15, "the outcome of a transaction is not known".
For example: "… was accepted, but the chain could not be read to see it:
RefuseUnavailable … Koios counts confirmations of a transaction it does not
return". On preprod such a read failed once while the payment had landed, as
the balance read afterwards showed. After this change, a failed read is tried
again within the same timeout. A transaction that was accepted is reported
as accepted, with how to check it, under a status that says so.

## Requirements

- **read-retried** — after the provider accepts a transaction, a failed read
  of the chain (an exception or a refusal of the provider) is retried, as
  "not found yet" is today, until the transaction is seen or
  `--confirm-timeout` runs out. Seen after a failed read, the transaction is
  confirmed, as if no read had failed.
- **accepted-reported** — when the time runs out and the transaction was
  accepted but not seen, the run stops with status 13, as for a transaction
  not seen in time. The message names the transaction, says it was accepted,
  gives the last read failure if there was one, and says how to check it:
  run `submit` on the bundle again, which finds it and does not send it twice.
  The receipt records it as sent with an unknown outcome, as today for status
  13.
- **unknown-kept** — status 15 stays for an outcome that is truly not known:
  the provider's answer to the submission itself failed or was not
  understood. It is no longer used for a transaction the provider accepted.
- **statuses-documented** — the table of exit statuses and the help say what
  13 and 15 now cover, for `send` and for `submit`.
- **retry-bounded** — retries are spaced as today's wait for "not found yet"
  and never outlast `--confirm-timeout`. A provider that always fails a read
  ends the run at the timeout, not before and not after.

## Decisions

- The advice of accepted-reported is corrected. Running `submit` on the bundle again finds the transaction if it has landed, and otherwise submits the same transaction again. That cannot pay twice, because its inputs can be spent only once. The phrase "does not send it twice" was not true while the transaction is still pending.
- `send` paying straight to the chain writes no bundle, so its advice for status 13 and 15 names the transaction and says to check it on the chain before sending the payment again. `submit` keeps the advice above.
- The message names the last failed read as such. When a later read succeeded without finding the transaction, it does not say that the last read failed.
- The wait takes its clock and its sleep from a record that production fills with the monotonic clock and `threadDelay`, so the tests run on a clock they move. The wait keeps one deadline, as before: no answer that comes after it is accepted, and nothing more is sent.

## Out of scope

The choice of chain backend and the provider's own answers (#50); the output
of `submit` (#99); what `balance` counts (#112).
