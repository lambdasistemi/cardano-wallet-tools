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
    )
import Cardano.Wallet.Tools.Ledger.Rules
    ( noRulesLine
    , packageLine
    )
import Cardano.Wallet.Tools.Wallet.Context (ContextSettings)
import Cardano.Wallet.Tools.Wallet.RulePackage
    ( Applied (..)
    , prepareRules
    )
import Cardano.Wallet.Tools.Wallet.Settings
    ( RuleSetting
    , bundleCheckLocalOverlayFile
    , bundleFile
    , networkMagicSetting
    , rulesWithLocalOverlay
    )
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except
    ( ExceptT (..)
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
    , checkContext :: ContextSettings
    -- ^ the signer's context layer
    }
    deriving stock (Eq, Show)

-- | The settings @bundle check@ reads, from the shared group.
bundleCheckParser :: Parser BundleCheckCommand
bundleCheckParser =
    ( \bundle magic (context, rules, local) ->
        BundleCheckCommand
            (BundleCheckOptions bundle)
            magic
            rules
            local
            context
    )
        <$> bundleFile
        <*> optional networkMagicSetting
        <*> rulesWithLocalOverlay bundleCheckLocalOverlayFile

{- | Read the context layer, the rule set package and the signer's own
overlay, as @sign@ does, then check the bundle under the package with the
layer's own keys and the signer's overlay joined to it. Standard error
says, whatever the bundle's outcome, which package was read and whether
its identity was pinned, or that no rules are applied; which context layer
is in use; and then the signer's file: its path and digest, and a line for
each payment key it declares, which is not opened here and is checked when
signing. A layer, a package or an overlay that is refused is the one line
of its refusal and the bundle is not read.
-}
runBundleCheckCommand
    :: String
    -> BundleCheckCommand
    -> IO (Either [String] CheckPassed)
runBundleCheckCommand invocation command = runExceptT $ do
    Applied applied _ file _ overlay _ <-
        refusal . ExceptT $
            prepareRules
                disclose
                invocation
                (checkContext command)
                (checkRules command)
                (checkLocalOverlay command)
    liftIO . mapM_ (TIO.hPutStrLn stderr) $
        foldMap
            (\given -> foldMap pure (localLine given) <> declaredKeyLines given)
            file
    ExceptT $
        runBundleCheckWith
            (maybe id joinedLocal overlay . snd <$> applied)
            (checkNetworkMagic command)
            (checkOptions command)
  where
    refusal = withExceptT (\text -> [T.unpack text])
    disclose package context =
        mapM_
            (TIO.hPutStrLn stderr)
            [maybe noRulesLine (uncurry packageLine) package, context]
