# Plan

Class: keeps product behaviour (release configuration, CI workflows, Nix
packaging, install docs). No Haskell source changes.

## Strategy

- Bump policy: drop `bump-patch-for-minor-pre-major` from
  `release-please-config.json` (keep `bump-minor-pre-major`). A `feat:`
  before 1.0 then raises the minor version, and nothing has to be removed
  after the release, unlike a one-time `release-as`.
- Version sync: rewrite only the value of the `version:` field, keeping
  the padding cabal-fmt wrote, and push the sync commit with the
  organisation CI app token so the release pull request's head runs CI.
- Binaries: copy the simple-cardano-keri-wallet pipeline: the release
  planner in `release.yml` dispatches `linux-release.yml` and
  `darwin-release.yml` with the tag; `nix/linux-release.nix`,
  `nix/darwin-release.nix`, `nix/linux-artifact-smoke.nix` and
  `.github/scripts/*` adapted from `sckw` to `cwt`.
- Docs: an Install section in README and docs.

## Live boundaries

- Hosted runners: `nixos` (Linux build), `ubuntu-latest` (install without
  Nix), `macos-15` (Darwin build and Homebrew install).
- GitHub release assets and the `lambdasistemi/homebrew-tap` formula
  (publication only on a dispatch with a tag).

## Slices (bisect-safe, one PR)

1. bump-policy-and-version-sync: config + sync workflow.
2. binary-pipeline: release planner dispatch, Linux and Darwin release
   workflows, Nix packaging, scripts, install docs.
