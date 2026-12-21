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
import Cardano.Wallet.Tools.Ledger.LocalOverlay
    ( declaredKeyLines
    , joinedLocal
    , localLine
    , refuseMalformed
    , refuseRedefinitions
    )
import Cardano.Wallet.Tools.Ledger.Rules
    ( noRulesLine
    , packageLine
    )
import Cardano.Wallet.Tools.Wallet.RulePackage (loadLocal, loadRules)
import Cardano.Wallet.Tools.Wallet.Settings
    ( RuleSetting
    , bundleCheckLocalOverlayFile
    , bundleFile
    , networkMagicSetting
    , rulesWithLocalOverlay
    )
import Control.Monad (forM_)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except
    ( ExceptT (..)
    , except
    , runExceptT
    , withExceptT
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
    , checkLocalOverlay :: Maybe FilePath
    -- ^ the signer's own overlay, joined to the package's
    }
    deriving stock (Eq, Show)

-- | The settings @bundle check@ reads, from the shared group.
bundleCheckParser :: Parser BundleCheckCommand
bundleCheckParser =
    ( \bundle magic (rules, local) ->
        BundleCheckCommand
            (BundleCheckOptions bundle)
            magic
            rules
            local
    )
        <$> bundleFile
        <*> optional networkMagicSetting
        <*> rulesWithLocalOverlay bundleCheckLocalOverlayFile

{- | Read the rule set package, if any, and the signer's own overlay, if
any, then check the bundle under the package with the overlay joined to
it, as @sign@ joins it. The package that was read is named on standard
error, with whether its identity was pinned, or the line that says no
rules are applied, whatever the bundle's outcome, and then the overlay: its path and
digest, and a line for each payment key it declares, which is not opened
here and is checked when signing. A package or an overlay that is
refused is the one line of its refusal and the bundle is not read.
-}
runBundleCheckCommand
    :: BundleCheckCommand -> IO (Either [String] CheckPassed)
runBundleCheckCommand command = runExceptT $ do
    applied <- refusal (ExceptT (loadRules (checkRules command)))
    let package = snd <$> applied
    liftIO . TIO.hPutStrLn stderr $
        maybe noRulesLine (uncurry packageLine) applied
    local <-
        refusal (traverse (ExceptT . loadLocal) (checkLocalOverlay command))
    forM_ ((,) <$> package <*> local) $
        refusal . except . uncurry refuseRedefinitions
    forM_ local (refusal . except . refuseMalformed)
    liftIO . forM_ local $ \overlay ->
        mapM_
            (TIO.hPutStrLn stderr)
            (localLine overlay : declaredKeyLines overlay)
    ExceptT $
        runBundleCheckWith
            (maybe id joinedLocal local <$> package)
            (checkNetworkMagic command)
            (checkOptions command)
  where
    refusal = withExceptT (\text -> [T.unpack text])
