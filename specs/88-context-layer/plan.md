# Plan — 88

One slice, in this order inside it:

1. the layer as data: format, reader, state against the committed identity,
   package selection; table and property tests;
2. the `cwt context` commands and the writing of the configuration file;
3. `sign` and `bundle check` read the layer; the pin table; the story;
4. help, `docs/context.md`, the pages that mention the overlay and the rules.

Constraints: no change to flake.nix, flake.lock, cabal.project or .github. A
package already in the build plan may be added to the cabal file. #79 changes
`SignView.hs`, `NetFlow.hs` and `SignBundle.hs` at the same time: here the view
gains one argument and one line.
