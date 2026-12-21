# Spec — 99 `submit` prints a summary at a terminal

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/99. Class:
changes behaviour (what `submit` prints when standard output is a terminal).

## Story

`cwt submit` prints its receipt as one JSON line of several hundred characters,
even at a terminal. A person running it reads nothing useful. Scripts and
`ckeri wallet` read the JSON, so that must not change for them.

## Requirements

- **summary-at-a-terminal** — when standard output is a terminal and `--json`
  is not given, `submit` prints a summary, one fact per line:
  - the run's outcome (and its reason, when the receipt has one);
  - the hash of the bundle file the run sent;
  - one line per transaction, in the bundle's order, with its identity, its
    outcome and, when confirmed, how (sent or found) and its point (slot and
    confirmations).

  The summary is computed from the same receipt value the JSON renders, so they
  cannot disagree.
- **json-unchanged** — when standard output is not a terminal, `submit` prints
  the JSON receipt byte for byte as today. `--receipt FILE` still writes the
  JSON receipt to the file in every case, and the statuses are unchanged
  (including 26).
- **json-option** — `--json` prints the JSON receipt at a terminal too. It is
  declared like the other settings (option, variable `CWT_JSON` and
  configuration key `json`) only if the settings module does so for switches;
  otherwise as an option alone. The decision is named.
- **terminal-detected-honestly** — the choice depends on standard output being
  a terminal (`hIsTerminalDevice stdout`), not on standard error or the
  environment. A test drives both branches: a pseudo-terminal, or the renderer
  behind a seam the command calls with the detected value.
- **docs** — the help and docs/wallet.md of `submit` show the summary and the
  JSON, and say when each is printed.

## Decisions

- **Two renderings, one receipt:** at a terminal, standard output gets a summary; anywhere else it gets the one-line JSON receipt, byte-identical to before (goldens captured from the base). Both are rendered from the same `Receipt` value. The terminal check is `hIsTerminalDevice stdout` in the real command.
- **Status 26 prints the JSON:** when the `--receipt` copy fails, standard output carries the whole JSON receipt, at a terminal too, and it is written before the diagnostic on standard error. A failing diagnostic write does not lose it.
- **`--json`:** an option only, with no variable and no configuration key, since no switch in Settings.hs has either. It prints the JSON at a terminal. At no terminal it changes nothing.
- **The cardano-ledger-rdf pin:** moved to v0.7.0.0 (280d885, tx-rdf-core 0.6.0.0) in the same release, so one release carries both. v0.7.0.0 adds the datum node of a resolved input, so one evidence test now counts the producer's datum by its label and the transaction its label names. No production code changed.

## Out of scope

Where `submit` finds witnesses (#98), and changing the receipt's JSON.
