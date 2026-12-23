# Data — 88

- Layer: pins in file order, vault records in file order, which reserved
  fields were present, own overlay, unused paths, identity, listing. A layer
  exists only when every file of it was accepted, and all of it comes from one
  read.
- Pin: package name, package identity, absolute directory. Name is the key.
- Vault record: absolute path, optional label, address. Path and label are the
  key.
- Layer state: absent, never committed, committed, or changed with its added,
  changed and removed files or without them when there is no baseline. Only
  `committed` is usable by `sign` and `bundle check`, and only it carries a
  layer to them.
- Selected package: none; an unpinned directory; a pin with the directory to
  read it from. A committed layer with pins never gives the second.
- Invariant: for one committed layer with at least one pin, whatever the
  settings say, the package that is applied has the identity of one of its
  pins, or the run is refused.
