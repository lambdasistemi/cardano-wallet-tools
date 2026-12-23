{- |
Module      : Cardano.Wallet.Tools.Wallet.RulePackage
Description : Which rule set package applies, and whose own keys join it
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The signer's rule set is a package directory. It is read only by the
loader of cardano-ledger-rdf, which refuses what it cannot apply whole
and tells the identity of what it read; this module adds the pin the
signer gave and the one line that says the package was refused.

A committed context layer says which packages are acceptable and which
keys are the signer's. @sign@ and @bundle check@ both ask here, so that
they cannot differ.
-}
module Cardano.Wallet.Tools.Wallet.RulePackage
    ( -- * What a run applies
      Applied (..)
    , prepareRules

      -- * Which package
    , Selection (..)
    , selectPackage
    ) where

import Cardano.Tx.RuleSet
    ( PackageIdentity
    , RuleSetPackage (..)
    , loadRuleSetPackage
    , renderPackageIdentity
    )
import Cardano.Wallet.Tools.Ledger.LocalOverlay
    ( LocalOverlay
    , joinOwnKeys
    , loadLocalOverlay
    , refuseMalformed
    , refuseRedefinitions
    , refuseUncommittedKeys
    )
import Cardano.Wallet.Tools.Ledger.Rules
    ( PinStatus (..)
    , packageRefusalLine
    , visible
    )
import Cardano.Wallet.Tools.Wallet.Context
    ( ContextSettings
    , Layer (..)
    , committedLayer
    , contextLine
    )
import Cardano.Wallet.Tools.Wallet.Context.Format
    ( Document (..)
    , Pin (..)
    , VaultRecord
    )
import Cardano.Wallet.Tools.Wallet.Settings (RuleSetting (..))
import Control.Monad (forM_)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except
    ( ExceptT (..)
    , except
    , runExceptT
    )
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.List (find)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import System.FilePath (equalFilePath)
import System.IO.Error (tryIOError)

-- | What @sign@ and @bundle check@ apply, all of it read and accepted.
data Applied = Applied
    { appliedPackage :: Maybe (PinStatus, RuleSetPackage)
    -- ^ the rule set package, and whether its identity was pinned
    , appliedContext :: Text
    -- ^ the line that says which context layer is in use
    , appliedFile :: Maybe LocalOverlay
    -- ^ the signer's @--local-overlay@ file, as read
    , appliedOwnKeys :: Maybe LocalOverlay
    -- ^ the layer's own keys, when a layer is in use
    , appliedOverlay :: Maybe LocalOverlay
    -- ^ what joins the package: the own keys and the file together
    , appliedVaults :: [VaultRecord]
    -- ^ the vault records of the layer, when a layer is in use
    }

{- | The layer first, then the package it and the settings ask for, then
the signer's file: everything that can refuse before the bundle is read.
The first action is told the package and the line of the layer once the
package is read, so that a command can say them before the signer's file
refuses. The invocation names the command a refusal asks to run.
-}
prepareRules
    :: (Maybe (PinStatus, RuleSetPackage) -> Text -> IO ())
    -> String
    -> ContextSettings
    -> Maybe RuleSetting
    -> Maybe FilePath
    -> IO (Either Text Applied)
prepareRules disclose invocation context setting file = runExceptT $ do
    layer <- ExceptT (committedLayer invocation context)
    let pins = maybe [] (documentPins . layerDocument . snd) layer
        own = layerOwn . snd <$> layer
    selection <- except (selectPackage pins setting)
    package <- ExceptT (loadSelected selection)
    liftIO (disclose package (contextLine layer))
    local <- traverse (ExceptT . loadLocal) file
    case (package, local) of
        (Nothing, Just _) ->
            except . Left $
                "local-overlay is set and there is no rule set package to join it to: name one with --rules, CWT_RULES or rules"
        _ -> pure ()
    forM_ package $ \(_, loaded) ->
        forM_ (catMaybes [local, own]) $
            except . refuseRedefinitions loaded
    forM_ local (except . refuseMalformed)
    forM_ ((,) <$> own <*> local) $
        except . uncurry refuseUncommittedKeys
    pure
        Applied
            { appliedPackage = package
            , appliedContext = contextLine layer
            , appliedFile = local
            , appliedOwnKeys = own
            , appliedOverlay =
                if null package
                    then Nothing
                    else maybe local (Just . (`joinOwnKeys` local)) own
            , appliedVaults =
                maybe [] (documentVaults . layerDocument . snd) layer
            }

-- | Which package a run applies, before anything of it is read.
data Selection
    = NoPackage
    | -- | the directory the settings name, with no pin of a layer to meet
      AsNamed RuleSetting
    | -- | a pin, and the identity the settings require beside it
      ByPin Pin (Maybe PackageIdentity)
    | -- | a directory the settings name, whose identity a pin must have
      AmongPins [Pin] RuleSetting
    deriving stock (Eq, Show)

{- | The table of pins and settings: with no pin the settings are read as
they are; with one, it applies when nothing is named; with several,
something must be named. A pinned name wins over a directory of the same
spelling.
-}
selectPackage :: [Pin] -> Maybe RuleSetting -> Either Text Selection
selectPackage pins setting = case (pins, setting) of
    ([], _) -> Right (maybe NoPackage AsNamed setting)
    ([pin], Nothing) -> Right (ByPin pin Nothing)
    (_, Nothing) ->
        Left $
            "the context layer pins several rule set packages: name one of "
                <> T.intercalate ", " (map (visible . pinName) pins)
                <> " with --rules, CWT_RULES or rules"
    (_, Just named) ->
        Right $
            case find ((== T.pack (ruleSetDirectory named)) . pinName) pins of
                Just pin -> ByPin pin (ruleSetPin named)
                Nothing -> AmongPins pins named

{- | Read the package of a selection. A package applied through a pin, or
whose identity is a pinned one, has matched its identity.
-}
loadSelected
    :: Selection -> IO (Either Text (Maybe (PinStatus, RuleSetPackage)))
loadSelected = \case
    NoPackage -> pure (Right Nothing)
    AsNamed setting -> loadRules setting
    ByPin pin required
        | Just other <- required
        , other /= pinIdentity pin ->
            pure . Left $
                "rules-identity "
                    <> renderPackageIdentity other
                    <> " is not the identity of the package pinned as "
                    <> visible (pinName pin)
                    <> ", "
                    <> renderPackageIdentity (pinIdentity pin)
        | otherwise ->
            first (pinned pin <>)
                <$> loadRules
                    (RuleSetting (pinDirectory pin) (Just (pinIdentity pin)))
    AmongPins pins setting ->
        loadRules setting >>= \case
            Right (Just (_, package))
                | packageId package `elem` map pinIdentity pins ->
                    pure (Right (Just (IdentityMatched, package)))
                | otherwise ->
                    pure . Left $
                        unpinned pins setting (packageId package)
            other -> pure (first (hint pins setting <>) other)
  where
    pinned pin =
        "the package pinned as "
            <> visible (pinName pin)
            <> " cannot be applied: "
    recorded pins setting =
        find
            (equalFilePath (ruleSetDirectory setting) . pinDirectory)
            pins
    hint pins setting = foldMap pinned (recorded pins setting)
    unpinned pins setting identity =
        hint pins setting
            <> "rule set refused: "
            <> visible (T.pack (ruleSetDirectory setting))
            <> ": its identity "
            <> renderPackageIdentity identity
            <> " is not one the context layer pins ("
            <> T.intercalate
                ", "
                [ visible (pinName p)
                    <> " "
                    <> renderPackageIdentity (pinIdentity p)
                | p <- pins
                ]
            <> ")"

{- | Load the package the settings name, with its pinned identity, when
there is one, and say whether the identity was pinned: the loader refuses
a package that has another identity than the pin, so one that loaded under
a pin has matched it. A refusal is the single line that names the
directory and the loader's reason.
-}
loadRules
    :: RuleSetting
    -> IO (Either Text (Maybe (PinStatus, RuleSetPackage)))
loadRules setting =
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
