{- |
Module      : Cardano.Wallet.Tools.Wallet.Context
Description : The signer's committed layer: reading it and judging it
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

A context layer is a directory of the signer's own files. It is read
once, by the package tree reader of cardano-ledger-rdf, and its identity
is the digest of the listing of what was read. The identity the signer
committed is in the wallet configuration file, outside the layer; only a
layer that has that identity is used by @sign@ and @bundle check@.
-}
module Cardano.Wallet.Tools.Wallet.Context
    ( -- * Where it is
      ContextSettings (..)
    , layerDirectory
    , layerPresent
    , absolutePath
    , baselineDirectory
    , keepsBaselinesApart

      -- * Reading it
    , Layer (..)
    , readLayer
    , documentFile
    , ownKeysFile

      -- * Committed or not
    , Baseline
    , Changes (..)
    , LayerState (..)
    , layerState
    , changesLines
    , baselinePath
    , readBaseline
    , listingBytes
    , committedLayer
    , contextLine
    ) where

import Cardano.Crypto.Hash (SHA256, hashToBytes, hashWith)
import Cardano.Tx.Package.Tree
    ( PackageTree (..)
    , TreeReason (..)
    , TreeRefusal (..)
    , readPackageTree
    )
import Cardano.Tx.RuleSet
    ( PackageIdentity
    , identityOfListing
    , renderPackageIdentity
    )
import Cardano.Tx.Shacl (Limits (..), defaultLimits)
import Cardano.Wallet.Tools.Ledger.LocalOverlay
    ( LocalOverlay
    , loadOwnKeys
    , refuseMalformed
    )
import Cardano.Wallet.Tools.Ledger.Rules (visible)
import Cardano.Wallet.Tools.Wallet.Context.Format
import Cardano.Wallet.Tools.Wallet.Context.Store (presence)
import Control.Exception (IOException, try)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.Either (fromRight)
import Data.List (isPrefixOf, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import System.Directory (canonicalizePath, makeAbsolute)
import System.FilePath
    ( dropTrailingPathSeparator
    , normalise
    , splitDirectories
    , takeDirectory
    , (</>)
    )

{- | The absolute path a layer records for a path as it is given: nothing
of it is resolved, so a link stays the link.
-}
absolutePath :: FilePath -> IO FilePath
absolutePath path =
    dropTrailingPathSeparator . normalise <$> makeAbsolute path

-- | What the settings say about the layer.
data ContextSettings = ContextSettings
    { contextNamed :: Maybe FilePath
    -- ^ the directory the flag, the variable or the key names
    , contextDefault :: FilePath
    -- ^ the directory used when none is named
    , contextCommitted :: Maybe PackageIdentity
    -- ^ @context-identity@ of the wallet configuration file
    , contextConfigFile :: FilePath
    -- ^ the wallet configuration file in use, there or not
    }
    deriving stock (Eq, Show)

-- | The directory of the layer.
layerDirectory :: ContextSettings -> FilePath
layerDirectory settings =
    fromMaybe (contextDefault settings) (contextNamed settings)

{- | Whether there is a layer to speak of: one is named, one was
committed, or something may be at the default place.
-}
layerPresent :: ContextSettings -> IO Bool
layerPresent settings = case (contextNamed settings, contextCommitted settings) of
    (Nothing, Nothing) ->
        fromRight True <$> presence (contextDefault settings)
    _ -> pure True

-- | The layer's document.
documentFile :: FilePath
documentFile = "context.json"

-- | The layer's own keys file.
ownKeysFile :: FilePath
ownKeysFile = "self.ttl"

-- | A layer of which every file was accepted, all from one read.
data Layer = Layer
    { layerDocument :: Document
    -- ^ what @context.json@ says
    , layerOwn :: LocalOverlay
    -- ^ the own keys
    , layerOwnBytes :: ByteString
    -- ^ @self.ttl@ as read
    , layerUnused :: [FilePath]
    -- ^ files and empty directories this version does not use
    , layerListing :: Map FilePath ByteString
    -- ^ the sha256 of each file, as hex, by path
    , layerIdentity :: PackageIdentity
    -- ^ the identity of the layer
    }

-- | Read a layer, or say in one line why it is refused.
readLayer :: FilePath -> IO (Either Text Layer)
readLayer directory =
    readPackageTree (maxInputBytes defaultLimits) directory >>= \case
        Left refusal -> pure (Left (refusedAt (treeWords refusal)))
        Right tree -> pure (first refusedAt (layerOf directory tree))
  where
    refusedAt why =
        "context layer refused: "
            <> visible (T.pack directory)
            <> ": "
            <> why

layerOf :: FilePath -> PackageTree -> Either Text Layer
layerOf directory tree = do
    reserved
    document <- required documentFile >>= parseDocument'
    own <- required ownKeysFile
    overlay <- loadOwnKeys (directory </> ownKeysFile) own
    refuseMalformed overlay
    pure
        Layer
            { layerDocument = document
            , layerOwn = overlay
            , layerOwnBytes = own
            , layerUnused = unused
            , layerListing = Map.map digestHex files
            , layerIdentity = identityOfListing (Map.toList files)
            }
  where
    files = treeFiles tree
    directories = treeDirectories tree
    parseDocument' =
        first (\why -> T.pack documentFile <> ": " <> why) . parseDocument
    required name =
        maybe
            (Left (T.pack name <> " is missing"))
            Right
            (Map.lookup name files)
    reserved =
        case [ name
             | name <- ["names.ttl", "rules"]
             , Map.member name files || Set.member name directories
             ] of
            [] -> Right ()
            name : _ ->
                Left $
                    T.pack name
                        <> ": this version does not read it and a newer cwt may"
    unused =
        filter
            (`notElem` [documentFile, ownKeysFile])
            (Map.keys files)
            <> [ path <> "/"
               | path <- Set.toList directories
               , not (holdsSomething path)
               ]
    holdsSomething path =
        any
            ((path <> "/") `isPrefixOf`)
            (Map.keys files <> Set.toList directories)

-- | The words of a refusal of the tree reader.
treeWords :: TreeRefusal -> Text
treeWords (TreeRefusal path reason) =
    foldMap (\p -> visible (T.pack p) <> ": ") path <> case reason of
        TreeNotADirectory -> "it is not a directory"
        TreeSymbolicLink -> "a symbolic link is not read"
        TreeSpecialFile -> "a special file is not read"
        TreeUnrepresentablePath ->
            "a name with a character that cannot be printed is not read"
        TreeOverLimit limit ->
            "the file is over " <> T.pack (show limit) <> " bytes"
        TreeUnreadable why -> "it cannot be read: " <> visible why

digestHex :: ByteString -> ByteString
digestHex = B16.encode . hashToBytes . hashWith @SHA256 id

{- | The listing of a layer's files: one line per file, the sha256 of its
bytes, two spaces and its path, sorted by the UTF-8 bytes of the path.
The identity of a layer is the sha256 of these bytes.
-}
listingBytes :: Map FilePath ByteString -> ByteString
listingBytes listing =
    BS.concat
        [ digest <> "  " <> path <> "\n"
        | (path, digest) <-
            sortOn
                fst
                [(TE.encodeUtf8 (T.pack p), d) | (p, d) <- Map.toList listing]
        ]

-- | Where the baselines are kept: beside the configuration file.
baselineDirectory :: ContextSettings -> FilePath
baselineDirectory settings =
    takeDirectory (contextConfigFile settings) </> "context-baseline"

{- | Whether the layer and the baselines are apart, by path and through
links: a layer that is, holds or lies in the directory of the baselines
would change with every commit of it.
-}
keepsBaselinesApart :: ContextSettings -> IO Bool
keepsBaselinesApart settings = do
    layer <- resolved (layerDirectory settings)
    kept <- resolved (baselineDirectory settings)
    pure (not (layer `isPrefixOf` kept || kept `isPrefixOf` layer))
  where
    resolved path = splitDirectories <$> canonicalizePath path

-- | Where the baseline of an identity is kept.
baselinePath :: ContextSettings -> PackageIdentity -> FilePath
baselinePath settings identity =
    baselineDirectory settings
        </> T.unpack
            (T.drop (T.length "sha256:") (renderPackageIdentity identity))

{- | The files of the baseline of an identity, when there is one. One whose
bytes are not the listing of that identity is a refusal.
-}
readBaseline
    :: ContextSettings
    -> PackageIdentity
    -> IO (Either Text (Maybe Baseline))
readBaseline settings identity =
    presence path >>= \case
        Left why -> pure (Left ("the baseline " <> visible why))
        Right False -> pure (Right Nothing)
        Right True ->
            try (BS.readFile path) >>= \case
                Left (problem :: IOException) ->
                    pure . Left $
                        "the baseline "
                            <> visible (T.pack path)
                            <> " cannot be read: "
                            <> visible (T.pack (show problem))
                Right bytes
                    | "sha256:" <> TE.decodeLatin1 (digestHex bytes)
                        == renderPackageIdentity identity ->
                        pure (Right (Just (listed bytes)))
                    | otherwise -> pure (Left refusal)
  where
    path = baselinePath settings identity
    refusal =
        "the baseline "
            <> visible (T.pack path)
            <> " is not the listing of "
            <> renderPackageIdentity identity
            <> ": remove it"
    listed bytes =
        Map.fromList
            [ (T.unpack (TE.decodeUtf8Lenient (BS.drop 2 rest)), digest)
            | line <- BS.split 0x0a bytes
            , not (BS.null line)
            , let (digest, rest) = BS.splitAt 64 line
            ]

-- | The sha256 of each file of a committed layer, as hex, by path.
type Baseline = Map FilePath ByteString

-- | The files of a layer that are not what the baseline lists.
data Changes = Changes
    { changesAdded :: [FilePath]
    , changesChanged :: [FilePath]
    , changesRemoved :: [FilePath]
    }
    deriving stock (Eq, Show)

-- | Each change, as a word and the file, in that order.
changesLines :: Changes -> [(Text, Text)]
changesLines (Changes added changed removed) =
    named "added" added
        <> named "changed" changed
        <> named "removed" removed
  where
    named word = map (\path -> (word, visible (T.pack path)))

-- | What a layer is against the committed identity.
data LayerState
    = NeverCommitted
    | Committed
    | -- | the files that changed, or nothing when there is no baseline
      Changed PackageIdentity (Maybe Changes)
    deriving stock (Eq, Show)

-- | Judge a layer against the committed identity and its baseline.
layerState
    :: Maybe PackageIdentity
    -> Maybe Baseline
    -> Layer
    -> LayerState
layerState committed baseline layer = case committed of
    Nothing -> NeverCommitted
    Just identity
        | identity == layerIdentity layer -> Committed
        | otherwise -> Changed identity (changesFrom <$> baseline)
  where
    now = layerListing layer
    changesFrom before =
        Changes
            (Map.keys (Map.difference now before))
            (Map.keys (Map.filter id (Map.intersectionWith (/=) now before)))
            (Map.keys (Map.difference before now))

{- | The layer @sign@ and @bundle check@ use: none when there is no layer at
all, or the one that has the committed identity, or why neither. The
invocation names the command that commits.
-}
committedLayer
    :: String
    -> ContextSettings
    -> IO (Either Text (Maybe (FilePath, Layer)))
committedLayer invocation settings =
    presence directory >>= \case
        Left why ->
            pure (Left ("context layer refused: " <> visible why))
        Right False -> pure absentLayer
        Right True ->
            readLayer directory >>= \case
                Left why -> pure (Left why)
                Right layer -> judged layer
  where
    directory = layerDirectory settings
    shown = visible (T.pack directory)
    commit = T.pack invocation <> " context commit"
    absentLayer = case (contextNamed settings, contextCommitted settings) of
        (_, Just identity) ->
            Left $
                "context-identity "
                    <> renderPackageIdentity identity
                    <> " is committed and the context layer "
                    <> shown
                    <> " is not there: restore the layer or remove context-identity from "
                    <> visible (T.pack (contextConfigFile settings))
        (Just _, Nothing) ->
            Left ("the context layer " <> shown <> " is not there")
        (Nothing, Nothing) -> Right Nothing
    judged layer = do
        baseline <-
            maybe
                (pure (Right Nothing))
                (readBaseline settings)
                (contextCommitted settings)
        pure $ do
            found <- baseline
            case layerState (contextCommitted settings) found layer of
                Committed -> Right (Just (directory, layer))
                NeverCommitted ->
                    Left $
                        "the context layer "
                            <> shown
                            <> " has never been committed: run "
                            <> commit
                Changed identity changes ->
                    Left $
                        "the context layer "
                            <> shown
                            <> " changed since "
                            <> renderPackageIdentity identity
                            <> " was committed: "
                            <> maybe unnamed named changes
                            <> "; to use it run "
                            <> commit
    named changes =
        T.intercalate
            ", "
            [word <> " " <> path | (word, path) <- changesLines changes]
    unnamed =
        "the files that changed cannot be named, there is no baseline"

-- | The line that says which layer is in use.
contextLine :: Maybe (FilePath, Layer) -> Text
contextLine = \case
    Nothing -> "context: none in use"
    Just (directory, layer) ->
        "context: "
            <> visible (T.pack directory)
            <> " "
            <> renderPackageIdentity (layerIdentity layer)
            <> " committed"
