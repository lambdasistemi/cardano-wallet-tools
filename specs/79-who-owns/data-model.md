# Data — 79

- Source of a name: the package, or the own keys file. Carried by the name,
  never written into its text.
- Name: a label, with its source. An identifier has zero or more.
- Identifier: kind and bytes, as today. A payment key, a stake key and a
  script of the same bytes are three identifiers.
- Signer place: the 1-based position in the bundle's signer list as written.
  An entry that is no key address keeps its position and matches no key.
- Invariant: an identifier with no name reads `unnamed`; none is left bare.
- Invariant: the text `[mine]` or `[bundle signer` on a row a person reads was
  written by the program.
