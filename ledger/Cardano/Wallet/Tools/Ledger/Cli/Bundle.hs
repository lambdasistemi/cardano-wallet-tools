{- |
Module      : Cardano.Wallet.Tools.Ledger.Cli.Bundle
Description : The @bundle check@ command: what it asks for, and its runner
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

@bundle check FILE@ reads one bundle v1 file and runs the offline
checks, with no network. The runner returns the summary when every
check passes, and otherwise one line per failed check; @cwt@ maps the
second to a non-zero exit.
-}
module Cardano.Wallet.Tools.Ledger.Cli.Bundle
    ( BundleCheckOptions (..)
    , runBundleCheck
    ) where

import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , bundleRefusals
    , decodeBundle
    , renderBundleRefusal
    )
import Data.ByteString qualified as BS
import System.IO.Error (ioeGetErrorString, tryIOError)

-- | What @cwt bundle check@ was asked to do.
newtype BundleCheckOptions = BundleCheckOptions
    { bundleCheckFile :: FilePath
    -- ^ the bundle file to check
    }
    deriving stock (Eq, Show)

{- | Read the file and run the offline checks: the summary when they all
pass, otherwise one line per failed check, or the reason the file could
not be read or decoded.
-}
runBundleCheck :: BundleCheckOptions -> IO (Either [String] String)
runBundleCheck (BundleCheckOptions path) = do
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
                [] -> Right (summary bundle)
                refusals -> Left (map renderBundleRefusal refusals)

-- | The summary line of a bundle whose checks all pass.
summary :: Bundle -> String
summary bundle =
    "ok: transactions="
        <> show (length (bundleTransactions bundle))
        <> " signers="
        <> show (length (bundleSigners bundle))
        <> " networkMagic="
        <> show (bundleNetworkMagic bundle)
