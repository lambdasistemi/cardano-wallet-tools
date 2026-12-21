{- |
Module      : Cardano.Wallet.Tools.Wallet.RulePackage
Description : Reading the signer's rule set package, through the shared loader
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The signer's rule set is a package directory. It is read only by the
loader of cardano-ledger-rdf, which refuses what it cannot apply whole
and tells the identity of what it read; this module adds the pin the
signer gave and the one line that says the package was refused.
-}
module Cardano.Wallet.Tools.Wallet.RulePackage
    ( loadRules
    , loadLocal
    ) where

import Cardano.Tx.RuleSet
    ( RuleSetPackage
    , loadRuleSetPackage
    )
import Cardano.Wallet.Tools.Ledger.LocalOverlay
    ( LocalOverlay
    , loadLocalOverlay
    )
import Cardano.Wallet.Tools.Ledger.Rules
    ( PinStatus (..)
    , packageRefusalLine
    )
import Cardano.Wallet.Tools.Wallet.Settings (RuleSetting (..))
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import System.IO.Error (tryIOError)

{- | Load the package the settings name, with its pinned identity, when
there is one, and say whether the identity was pinned: the loader refuses
a package that has another identity than the pin, so one that loaded under
a pin has matched it. A refusal is the single line that names the
directory and the loader's reason.
-}
loadRules
    :: Maybe RuleSetting
    -> IO (Either Text (Maybe (PinStatus, RuleSetPackage)))
loadRules Nothing = pure (Right Nothing)
loadRules (Just setting) =
    first (packageRefusalLine directory)
        . fmap (Just . (,) status)
        <$> loadRuleSetPackage (ruleSetPin setting) directory
  where
    directory = ruleSetDirectory setting
    status =
        maybe IdentityNotPinned (const IdentityMatched) (ruleSetPin setting)

{- | Read the signer's own overlay: its bytes, then the overlay they
spell, or the one line that says why not.
-}
loadLocal :: FilePath -> IO (Either Text LocalOverlay)
loadLocal path =
    tryIOError (BS.readFile path) >>= \case
        Left _ ->
            pure (Left ("cannot read the local overlay file: " <> T.pack path))
        Right bytes -> pure (loadLocalOverlay path bytes)
