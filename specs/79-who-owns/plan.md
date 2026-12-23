# Plan — 79

One slice; everything lands in one behaviour commit. Order inside it:

1. `Ledger.Names` with its tests: sources, marks, labels that are hostile,
   blank or addresses, signer places;
2. the view and the line after the vault is opened, golden files, existing
   expectations;
3. docs/bundle.md.

Constraints: no new package. No change to flake.nix, flake.lock,
cabal.project or .github. Edits in `Command/Sign.hs` and `LocalOverlay.hs`
stay small: another branch changes how the package is chosen there.
