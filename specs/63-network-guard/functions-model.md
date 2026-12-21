# Functions — 63

Only new or changed signatures.

- `bundleRefusals :: Bundle -> [BundleRefusal]` — unchanged signature;
  also yields the two network cases (data-model).
- `renderBundleRefusal :: BundleRefusal -> String` — unchanged
  signature; renders the two cases.
- `BundleCheckCommand` gains a field
  `checkNetworkMagic :: Maybe Word32` read by `networkMagicSetting`.

Helper names and placement inside the ledger library are the commit
owner's, under the modules model.
