# Spec — 100 check and sign say which rules were applied

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/100.
Class: changes behaviour (what `bundle check` and `sign` print on standard
error).

## Story

A co-signer runs `cwt bundle check` and `cwt sign` on a bundle. Today
nothing says when no rule set package was applied, a pinned and an
unpinned package print the same line, and `sign` refused by the rules
prints the violations without the package that refused them. After this
change the co-signer reads, in words, which rules were applied, whether
the package's identity was checked against a pin, and which package
refused.

## Requirements

- **check-says-no-rules** — `bundle check` with no rule set package prints
  the line `no rules applied` on standard error. Standard output is
  unchanged byte for byte (`ok: transactions=N signers=M networkMagic=K`).
  With a package, the line is absent.
- **sign-says-no-rules-before-unlock** — `sign` with no rule set package
  prints `no rules applied` as the first line of the view it shows before
  the key is opened: before the passphrase is asked and before
  `signing with …`. With a package, the line is absent.
- **package-line-says-pin** — the `rule set:` line of both commands says
  `identity matched` when `--rules-identity` (or its variable or
  configuration key) pinned the package, and `identity not pinned` when
  nothing pinned it.
- **sign-refusal-names-package** — `sign` refused by the rules prints the
  `rule set:` line (name, version, identity, pin status) on standard error
  before the violation lines, as `bundle check` does.
- **exit-statuses-unchanged** — 0 for a passing check, 22 for a refused
  check, 25 for a refused sign, 1 for a usage error; no case changes status.
- **docs-match-binary** — docs/bundle.md and docs/wallet.md show the new lines.

## Decisions

- **Lines:** `rule set: <name> <version> <identity>, identity matched` or
  `…, identity not pinned`; `bundle check` keeps `, vocabulary <iri>
  <version>` after the pin status. Without a package, the one line
  `no rules applied`.
- **Where:** standard error only, so the summary on standard output stays a
  contract for scripts. `bundle check` prints `no rules applied` where it
  would print the `rule set:` line; `sign` prints it first in the view.
- **Pin status:** a package that loaded with a pin has matched it (a
  mismatch is refused before, unchanged); the loaded package carries
  whether a pin was given, and the line is drawn from that.
- **Not taken:** a new line on standard output; wording of the violations
  themselves (#86).

## Out of scope

The full view before the passphrase (#83), refusal wording and duplicate
violation lines (#86), mandatory pins (#88), the network-mismatch refusal
(#63, merged), `send`, and the `sign-tx` path (#47).
