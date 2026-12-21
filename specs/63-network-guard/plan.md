# Plan — 63

One slice, one commit owner, one persistent auditor (OWNER).

## Strategy

The guard is two new refusals in the shared offline checks
(`bundleRefusals`), which every command already runs before any key,
provider or witness work. Commands gain no network logic of their own,
except:

- `bundle check` gains the same optional network-magic setting `sign`
  reads, compared to the declared magic after the offline checks;
- `submit` keeps its provider question; its own signer-network test
  becomes redundant with the shared check and is removed in the same
  diff (no two paths for one rule);
- `send` treats a network refusal of its version 2 candidate as a
  refusal, not as a reason to write version 1.

## Live boundaries

The devnet acceptance (`nix run .#devnet-acceptance`) builds, checks,
signs and submits consistent test-network bundles: it is the live
control that the guard does not refuse a real bundle.

## Slice

- network-guard — everything above, with its tests, help snapshot and
  the paragraph in `docs/bundle.md` naming the guard and its limit.
