# Tasks (#61)

## Slice: isolate-singular-from-consumers

- [x] remove-singular-root-input — the root flake declares no Singular input and its lock holds no Singular or path node
- [x] pin-singular-for-devnet-acceptance — the devnet acceptance runs the same Singular revision's bundle through `nix run .#devnet-acceptance`
- [x] consumer-lock-check — a hosted job locks a minimal consumer, counts Singular and path nodes, with a base-revision control
- [x] consumer-evaluates-on-nix-2-24-9 — the consumer evaluates under Nix 2.24.9 in the hosted job
