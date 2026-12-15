# Release 0.2.0 with installable cwt

Issue: https://github.com/lambdasistemi/cardano-wallet-tools/issues/31 (includes #23)

## User stories

- A person installs `cwt` from the release page on Linux x86_64 (AppImage,
  .deb, .rpm) or macOS aarch64 (tarball, Homebrew), without building from
  source, and `cwt --version` names the release.
- A project that mounts the `wallet` command tree pins a released version.

## Requirements

- first-release-is-0.2.0: with the commits on main, release-please proposes
  0.2.0, not 0.1.1. Names stay `cardano-wallet-tools` (package), `cwt`
  (command), `wallet` (mounted subcommand).
- version-sync-keeps-cabal-formatted: the release pull request's version
  sync leaves `cardano-wallet-tools.cabal` passing `cabal-fmt -c`; the old
  sync fails it.
- release-pull-request-runs-checks: the head of the release pull request,
  including the version-sync commit, receives every required hosted check.
- release-attaches-binaries: when release-please creates a release, the
  Linux and macOS artifacts are built from the tag, smoke-tested without
  Nix, and attached with their SHA256SUMS; the pipeline is the one
  simple-cardano-keri-wallet uses.
- release-planner-keeps-dispatch: `release.yml` keeps `workflow_dispatch`.
- pull-request-builds-artifacts: a pull request touching the packaging
  builds and smoke-tests the artifacts and publishes nothing.

## Rejection behaviour

- A pull request never mutates a release or the Homebrew tap.
- An artifact whose checksum or `cwt --version` does not match is not
  published.

## Observable success

- Release pull request shows 0.2.0 and is green on every required check.
- The v0.2.0 release page carries the six assets; a downloaded asset runs
  `cwt --version` and prints `cwt 0.2.0-commit-<sha>`.
