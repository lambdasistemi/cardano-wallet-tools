# Data model (#61)

- **Singular pin**: one full 40-hex revision of github:lambdasistemi/singular
  plus the output name `release-bundle`; value unchanged
  (6193aa6537b46020e7b2c192c559d6c6566b15fa).
- **Consumer lock counts**: total nodes, Singular nodes (node key or locked
  repo naming singular), `path` nodes (locked or original type `path`).
  Invariant on the branch: Singular = 0, path = 0. Control invariant on the
  base-revision consumer: Singular > 0 and path = 5.
