# Functions — 88 (new, exported; names may be refined, meanings not)

- `readLayer :: FilePath -> IO (Either LayerRefusal Layer)`
- `layerState :: Maybe PackageIdentity -> Maybe Baseline -> LayerListing -> Either LayerRefusal LayerState`
- `selectPackage :: [Pin] -> Maybe RuleSetting -> Either SelectionRefusal SelectedPackage`
  — which package to read; the identity is compared when it is read
- `setConfigurationLine :: PackageIdentity -> ByteString -> Either Text ByteString`
  — the configuration file with the committed identity and every other byte kept
- `signerView` gains the context line as one argument
