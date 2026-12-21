{- |
Module      : Cardano.Wallet.Tools.Ledger.Cli.Bundle
Description : The @bundle check@ command: what it asks for, and its runner
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

@bundle check FILE@ reads one bundle file, version 1 or 2, and runs the offline
checks, and the signer's rule set when one is given, with no network.
The runner returns the summary when every check passes, and otherwise
one line per failed check or violated rule; @cwt@ maps the second to a
non-zero exit.
-}
module Cardano.Wallet.Tools.Ledger.Cli.Bundle
    ( BundleCheckOptions (..)
    , runBundleCheck
    , runBundleCheckWith
    , CheckPassed (..)
    ) where

import Cardano.Tx.RuleSet (RuleSetPackage)
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , bundleRefusals
    , decodeBundle
    , networkMagicMismatch
    , renderBundleRefusal
    )
import Cardano.Wallet.Tools.Ledger.Rules
    ( evaluateBundle
    , renderBundleRulesRefusal
    , renderTransactionReport
    )
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Word (Word32)
import System.IO.Error (ioeGetErrorString, tryIOError)

-- | What @cwt bundle check@ was asked to do.
newtype BundleCheckOptions = BundleCheckOptions
    { bundleCheckFile :: FilePath
    -- ^ the bundle file to check
    }
    deriving stock (Eq, Show)

-- | A bundle that passes: the summary, and what the rules remark.
data CheckPassed = CheckPassed
    { checkSummary :: String
    -- ^ the one line of the result
    , checkNotices :: [String]
    -- ^ the warnings and information of the rules
    }
    deriving stock (Eq, Show)

{- | Read the file and run the offline checks: the summary when they all
pass, otherwise one line per failed check, or the reason the file could
not be read or decoded.
-}
runBundleCheck :: BundleCheckOptions -> IO (Either [String] String)
runBundleCheck options =
    fmap checkSummary <$> runBundleCheckWith Nothing Nothing options

{- | 'runBundleCheck', applying the signer's rule set after the offline
checks when one is given, and refusing a bundle built for another network
magic than the one the command was told when it was told one. The magic is
compared after the offline checks and before the rules.
-}
runBundleCheckWith
    :: Maybe RuleSetPackage
    -> Maybe Word32
    -> BundleCheckOptions
    -> IO (Either [String] CheckPassed)
runBundleCheckWith rules told (BundleCheckOptions path) = do
    contents <- tryIOError (BS.readFile path)
    pure $ case contents of
        Left failure ->
            Left
                [ "cannot read "
                    <> show path
                    <> ": "
                    <> ioeGetErrorString failure
                ]
        Right bytes -> case decodeBundle bytes of
            Left refusal -> Left [renderBundleRefusal refusal]
            Right bundle -> case bundleRefusals bundle of
                [] -> case told of
                    Just given
                        | given /= bundleNetworkMagic bundle ->
                            Left
                                [ networkMagicMismatch
                                    given
                                    (bundleNetworkMagic bundle)
                                ]
                    _ -> ruled bundle
                refusals -> Left (map renderBundleRefusal refusals)
  where
    ruled bundle = case maybe (Right []) (`evaluateBundle` bundle) rules of
        Left refusal ->
            Left (map T.unpack (renderBundleRulesRefusal refusal))
        Right reports ->
            Right
                CheckPassed
                    { checkSummary = summary bundle
                    , checkNotices =
                        map T.unpack (concatMap renderTransactionReport reports)
                    }

-- | The summary line of a bundle whose checks all pass.
summary :: Bundle -> String
summary bundle =
    "ok: transactions="
        <> show (length (bundleTransactions bundle))
        <> " signers="
        <> show (length (bundleSigners bundle))
        <> " networkMagic="
        <> show (bundleNetworkMagic bundle)
