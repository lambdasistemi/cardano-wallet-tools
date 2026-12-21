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
import Cardano.Wallet.Tools.Ledger.Rules (packageLine)
import Cardano.Wallet.Tools.Wallet.RulePackage (loadRules)
import Cardano.Wallet.Tools.Wallet.Settings
    ( RuleSetting
    , bundleFile
    , networkMagicSetting
    , rulesSetting
    )
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Word (Word32)
import OptEnvConf (Parser, optional)
import System.IO (stderr)

-- | What @bundle check@ was asked to do.
data BundleCheckCommand = BundleCheckCommand
    { checkOptions :: BundleCheckOptions
    -- ^ the bundle to check
    , checkNetworkMagic :: Maybe Word32
    -- ^ the network magic the command is told it is on, when it is told
    , checkRules :: Maybe RuleSetting
    -- ^ the rule set package its transactions must satisfy, and its pin
    }
    deriving stock (Eq, Show)

-- | The settings @bundle check@ reads, from the shared group.
bundleCheckParser :: Parser BundleCheckCommand
bundleCheckParser =
    ( BundleCheckCommand . BundleCheckOptions
        <$> bundleFile
        <*> optional networkMagicSetting
    )
        <*> rulesSetting

{- | Read the rule set package, if any, then check the bundle. The
package that was read is named on standard error, whatever the bundle's
outcome; a package that is refused is the one line of its refusal and
the bundle is not read.
-}
runBundleCheckCommand
    :: BundleCheckCommand -> IO (Either [String] CheckPassed)
runBundleCheckCommand command =
    loadRules (checkRules command) >>= \case
        Left refusal -> pure (Left [T.unpack refusal])
        Right package -> do
            mapM_ (TIO.hPutStrLn stderr . packageLine) package
            runBundleCheckWith
                package
                (checkNetworkMagic command)
                (checkOptions command)
