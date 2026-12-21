# Plan (#61)

Class: keeps product behaviour (build plumbing and CI wiring). No Haskell,
script assertion or format changes.

## Strategy

Singular leaves the root flake's inputs. Its pin (the full revision above)
moves to one tracked, test-only place that the devnet acceptance resolves; the
root `flake.lock` loses the `singular` subtree. The acceptance programs `cwt`,
`wallet-host-example` and `devnet-mint-token` stay the root flake's own builds,
and `nix run .#devnet-acceptance` stays the one command.

A new hosted CI job writes a minimal consumer flake that takes this repository
at the checked-out revision, locks it, counts Singular and `path` nodes, and
evaluates the consumer under Nix 2.24.9. Its control runs the same count (and
the same Nix 2.24.9 evaluation, where reproducible) against a consumer of base
revision 5581803 and requires the defect to be found.

## Constraints

- No second lock of the root flake's inputs (no drift of haskell.nix, nixpkgs
  or CHaP pins between two lock files).
- Singular's bundle is built from Singular's own lock at the pinned revision,
  as today (the root flake declares no `follows` for it), so the bundle store
  path is unchanged.
- The pinned nixpkgs revisions no longer carry `nixVersions.nix_2_24`; Nix
  2.24.9 comes from another pinned source.
- Live boundary: the devnet acceptance and the consumer lock need network and a
  Nix daemon; both are hosted CI steps, not sandboxed checks.

## Slices

One slice: `isolate-singular-from-consumers`.
