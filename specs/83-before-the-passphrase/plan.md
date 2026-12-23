# Plan — 83

One slice, one behaviour commit. Order inside it:

1. the vault refusals: what is known before the passphrase, and one cause after;
2. the signer opened in two steps, reading then unlocking, the prompt given by
   the command;
3. the record of a vault, the block, the checks and their order in `sign`;
4. docs, help, golden files.

Constraints: no change to flake.nix, flake.lock, cabal.project or .github. No
new package in the build plan; a library already in it may be added to a
component. The vault file is read once: the bytes judged are the bytes opened.
