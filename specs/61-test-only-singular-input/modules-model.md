# Modules model (#61)

| Module | Responsibility after the change | Depends on |
|---|---|---|
| root `flake.nix` / `flake.lock` | the libraries, `cwt`, release artifacts, checks and the devnet acceptance app; no test-only input | haskell.nix, nixpkgs, CHaP, release tooling |
| Singular pin (test-only, new location) | the one full revision of Singular whose bundle the devnet acceptance runs | Singular's own flake and lock |
| devnet acceptance app | resolves the pinned Singular bundle and runs `devnet/acceptance.sh` unchanged with the root's builds | root builds, Singular pin |
| consumer lock check (new, hosted) | locks a minimal consumer of this repository, counts Singular and `path` nodes, evaluates it on Nix 2.24.9, with a base-revision control | this repository at the checked-out revision, Nix 2.24.9 |
| `.github/workflows/ci.yml` | builds and runs the above; devnet acceptance job kept | — |

Dependency direction: the root flake never points at the Singular pin as a flake
input; only the devnet acceptance path reads it.
