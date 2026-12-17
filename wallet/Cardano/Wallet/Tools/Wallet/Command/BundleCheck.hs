{- |
Module      : Cardano.Wallet.Tools.Wallet.Command.BundleCheck
Description : @bundle check@: the offline checks and rules of a bundle
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0
-}
module Cardano.Wallet.Tools.Wallet.Command.BundleCheck
    ( BundleCheckCommand (..)
    , bundleCheckParser
    , runBundleCheckCommand
    ) where

import Cardano.Wallet.Tools.Ledger.Cli.Bundle
    ( BundleCheckOptions (..)
    , CheckPassed
    , runBundleCheckWith
    )
import Cardano.Wallet.Tools.Wallet.RuleSet (loadRuleSet)
import Cardano.Wallet.Tools.Wallet.Settings (bundleFile, rulesFile)
import Data.Text qualified as T
import OptEnvConf (Parser)

-- | What @bundle check@ was asked to do.
data BundleCheckCommand = BundleCheckCommand
    { checkOptions :: BundleCheckOptions
    -- ^ the bundle to check
    , checkRules :: Maybe FilePath
    -- ^ the rule set its transactions must satisfy
    }
    deriving stock (Eq, Show)

-- | The settings @bundle check@ reads, from the shared group.
bundleCheckParser :: Parser BundleCheckCommand
bundleCheckParser =
    (BundleCheckCommand . BundleCheckOptions <$> bundleFile)
        <*> rulesFile

-- | Read the rule set, if any, then check the bundle.
runBundleCheckCommand
    :: BundleCheckCommand -> IO (Either [String] CheckPassed)
runBundleCheckCommand command = do
    loaded <- traverse loadRuleSet (checkRules command)
    case sequence loaded of
        Left refusal -> pure (Left [T.unpack refusal])
        Right rules -> runBundleCheckWith rules (checkOptions command)
