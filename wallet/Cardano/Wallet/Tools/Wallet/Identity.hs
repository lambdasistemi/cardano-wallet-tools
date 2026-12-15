{- |
Module      : Cardano.Wallet.Tools.Wallet.Identity
Description : The release and the commit a program was built from
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

@opt-env-conf@ states the version of a program in its @--version@ and
in the help of the program. This module is that version: the release of
the package and, as a tag, the commit the program was built from, so
that both are stated wherever the library states the version.

The Haskell build never knows the commit, which the commit must not
invalidate: the executable carries a fixed-width slot, and the Nix
packaging overwrites the slot's payload in a copy of the built
executable. A build nobody stamped, such as a bare @cabal build@, reads
@unknown@.
-}
module Cardano.Wallet.Tools.Wallet.Identity
    ( builtVersion
    , releaseVersion
    , builtCommit
    , commitFromSlot
    , commitSlot
    ) where

import Data.Version (Version (..), makeVersion, versionBranch)
import Paths_cardano_wallet_tools qualified as Paths

{- | The version @opt-env-conf@ states: the release, then the commit as
the tag @commit-REV@.
-}
builtVersion :: Version
builtVersion = Version (versionBranch releaseVersion) ["commit-" <> builtCommit]

{- | The release of this package: its first three version components (the
fourth is always @0@ in a release, as the manifest writes it).
-}
releaseVersion :: Version
releaseVersion = makeVersion (take 3 (versionBranch Paths.version))

{- | The slot the Nix packaging stamps: a fixed marker, then a payload of
64 bytes, @unknown@ padded with @#@ until stamped.
-}
commitSlot :: String
commitSlot =
    "CWT-COMMIT-SLOT-V1:unknown#########################################################"
{-# NOINLINE commitSlot #-}

-- | The commit a slot states, or @unknown@ when its payload is empty.
commitFromSlot :: String -> String
commitFromSlot slot =
    case takeWhile (/= '#') (drop (length marker) slot) of
        "" -> "unknown"
        commit -> commit
  where
    marker :: String
    marker = "CWT-COMMIT-SLOT-V1:"

-- | The commit stamped into this executable, or @unknown@.
builtCommit :: String
builtCommit = commitFromSlot commitSlot
