{- |
Module      : Cardano.Wallet.Tools.Wallet.RuleSet
Description : Read the files of the signer's rule set
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

All the input and output of a rule set is here: the rule set file, the
shape files of its directory, its overlay and its blueprints, the paths
relative to the directory of the rule set file. Each is read once, and
no further than the limit of the checker. What the bytes mean is the
ledger library's business.
-}
module Cardano.Wallet.Tools.Wallet.RuleSet
    ( loadRuleSet
    ) where

import Cardano.Wallet.Tools.Ledger.Rules
    ( Manifest (..)
    , RuleSet
    , RuleSetRefusal (..)
    , RuleSetSources (..)
    , compileRuleSet
    , maxSourceBytes
    , parseManifest
    , renderRuleSetRefusal
    )
import Control.Exception (IOException, try)
import Control.Monad (forM, when)
import Control.Monad.Trans.Except
    ( ExceptT (..)
    , except
    , runExceptT
    , throwE
    )
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (isSuffixOf, sort)
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (listDirectory)
import System.FilePath (takeDirectory, (</>))
import System.IO (IOMode (ReadMode), withBinaryFile)

-- | The rule set of the file, or one line saying why it is refused.
loadRuleSet :: FilePath -> IO (Either Text RuleSet)
loadRuleSet path = fmap (first renderRuleSetRefusal) . runExceptT $ do
    bytes <- source path
    manifest <- except (parseManifest path bytes)
    let beside file = takeDirectory path </> file
        directory = beside (manifestShapes manifest)
    names <- reading directory (listDirectory directory)
    shapeFiles <-
        case sort [n | n <- names, ".shacl.ttl" `isSuffixOf` n] of
            [] ->
                throwE
                    ( RuleSetRefusal
                        directory
                        "no *.shacl.ttl file in the shapes directory"
                    )
            found -> pure (map (directory </>) found)
    shapes <- forM shapeFiles $ \file -> (,) file <$> source file
    overlay <-
        forM (beside <$> manifestOverlay manifest) $ \file ->
            (,) file <$> source file
    blueprints <-
        forM (manifestBlueprints manifest) $ \(script, name) -> do
            let file = beside name
            (,,) script file <$> source file
    except $
        compileRuleSet
            RuleSetSources
                { sourcesFile = path
                , sourcesManifest = manifest
                , sourcesShapes = shapes
                , sourcesOverlay = overlay
                , sourcesBlueprints = blueprints
                }

-- | The bytes of a file of the rule set, within the limit.
source :: FilePath -> ExceptT RuleSetRefusal IO ByteString
source file = do
    bytes <-
        reading file . withBinaryFile file ReadMode $ \handle ->
            BS.hGet handle (maxSourceBytes + 1)
    when (BS.length bytes > maxSourceBytes) . throwE $
        RuleSetRefusal file "limit exceeded: input bytes"
    pure bytes

reading :: FilePath -> IO a -> ExceptT RuleSetRefusal IO a
reading file action =
    ExceptT $
        first
            ( \(problem :: IOException) ->
                RuleSetRefusal file ("cannot read: " <> T.pack (show problem))
            )
            <$> try action
