{- |
Module      : Cardano.Wallet.Tools.Wallet.Command.BundleCheck
Description : @bundle check@: the offline checks of a bundle file
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0
-}
module Cardano.Wallet.Tools.Wallet.Command.BundleCheck
    ( bundleCheckParser
    ) where

import Cardano.Wallet.Tools.Ledger.Cli.Bundle
    ( BundleCheckOptions (..)
    )
import Cardano.Wallet.Tools.Wallet.Settings (bundleFile)
import OptEnvConf (Parser)

-- | The settings @bundle check@ reads, from the shared group.
bundleCheckParser :: Parser BundleCheckOptions
bundleCheckParser = BundleCheckOptions <$> bundleFile
