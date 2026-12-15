# Modules model

No Haskell module changes.

- `nix/linux-release.nix`, `nix/darwin-release.nix`,
  `nix/linux-artifact-smoke.nix`: packaging of the `cwt` executable the
  flake already builds (`packages.cwt`, stamped with the commit). Depend on
  the flake; nothing depends on them but the release workflows.
- `.github/scripts/`: release mode, program check, install tests,
  publication and tap update, called only by the release workflows.
