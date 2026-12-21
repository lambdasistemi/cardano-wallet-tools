# Spec — 71 help of key-taking commands fits one screen

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/71. Class:
changes behaviour (the text a user reads).

## Story

A signer types `cwt sign --help` on a terminal of 24 lines. The whole page is in
view: what the command does and every option on one line each. The environment
variables and config keys remain documented, but they are not on the page.

## Requirements

- **one-screen** — `cwt <command> --help` is at most 24 lines for every command
  the parser declares, and so is `cwt --help`. The test gets the commands from
  the parser itself, not from a list written in the test, so a new command is
  bounded too. The 42-line bound in LocalOverlaySpec becomes 24.
- **every-option-listed** — each page names every option and switch the
  command accepts, with its metavariable and a one-line description. The test
  derives the option set from the parser and checks it against the page.
  Nothing a user can pass is missing from the page.
- **env-config-documented** — every environment variable and config key the
  parser declares is documented, with the option it sets, in `docs/wallet.md`
  (or a page it links). The test derives the set from the parser and checks it
  against the docs. A fuller help that prints them is allowed; it is not
  required.
- **parsing-unchanged** — options, environment variables and config keys
  parse as before. The existing parse tests pass unchanged. Only the help text
  and its golden snapshots change.
- **docs** — the docs show one help page as a user sees it, and the help
  snapshots under `test/fixtures/help/` are regenerated.

## Decisions

- The page is rendered by the wallet itself (A-001). The library renders a page of
  three lines or more per setting, with no hook. A sibling module answers
  `--help` from the parser's own docs and hands every other invocation to the
  library unchanged.
- A command's page lists the settings declared above it that it accepts (for
  example `--wallet-config`).
- Only environment variables and config keys move to the docs. A page keeps the
  exit statuses and examples it carried before (status 26 on `submit`, status
  27 and the example on `send`).

## Out of scope

Renaming options, environment variables or config keys. Error messages.
