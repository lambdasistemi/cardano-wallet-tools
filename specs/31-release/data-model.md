# Data model

- `.release-please-manifest.json` `"."`: the released semver, the single
  source of the version; the cabal `version:` is its PVP form `x.y.z.0`.
- Release assets: `cwt-<version>-x86_64-linux.{AppImage,deb,rpm,SHA256SUMS}`
  and `cwt-<version>-aarch64-darwin.{tar.gz,SHA256SUMS}`.
