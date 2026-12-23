# Plan — 81

One slice; everything lands in one behaviour commit. Order inside it:

1. pure parts with table and property tests: amounts, slot conversion,
   network names, the flow and its balance;
2. the view: first lines, ADA in the rows people read, UTF-8 output;
3. golden files, existing expectations, docs/bundle.md.

Constraints: no new package but `time`, which ships with GHC. No change to
flake.nix, flake.lock, cabal.project or .github.
