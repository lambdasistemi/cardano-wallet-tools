{- |
Module      : Cardano.Wallet.Tools.Wallet.Command.Context
Description : @context@: the signer's committed layer
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The five commands of the context layer. None opens a vault, asks for a
passphrase or reads a key: they read and write the signer's own files.
-}
module Cardano.Wallet.Tools.Wallet.Command.Context
    ( ContextCommand (..)
    , contextCommands
    , runContextCommand
    , runContextCommandWith
    , WriteStep (..)
    ) where

import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Address (Addr (..))
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Hashes (KeyHash (..))
import Cardano.Tx.RuleSet
    ( PackageIdentity
    , RuleSetPackage (..)
    , loadRuleSetPackage
    , packageIdentity
    , parsePackageIdentity
    , renderPackageIdentity
    )
import Cardano.Wallet.Tools.Ledger.Address (addressText)
import Cardano.Wallet.Tools.Ledger.LocalOverlay
    ( declaredPaymentKeys
    , entitiesOverlay
    , loadOwnKeys
    , payerOverlay
    , refuseMalformed
    )
import Cardano.Wallet.Tools.Ledger.Rules
    ( packageRefusalLine
    , visible
    )
import Cardano.Wallet.Tools.Wallet.Context
import Cardano.Wallet.Tools.Wallet.Context.Format
import Cardano.Wallet.Tools.Wallet.Context.Store
import Cardano.Wallet.Tools.Wallet.Settings (contextSettings)
import Control.Exception (bracket)
import Control.Monad (forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except
    ( ExceptT (..)
    , except
    , runExceptT
    , throwE
    )

import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List (find, isPrefixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import OptEnvConf
import System.Directory
    ( canonicalizePath
    , createDirectoryIfMissing
    , makeAbsolute
    , removeFile
    )
import System.FilePath
    ( dropTrailingPathSeparator
    , normalise
    , splitDirectories
    , takeDirectory
    , (</>)
    )
import System.IO.Error (catchIOError, tryIOError)

-- | What a @context@ command was asked to do.
data ContextCommand
    = ContextInit ContextSettings
    | ContextPin ContextSettings FilePath (Maybe PackageIdentity)
    | ContextVault ContextSettings FilePath Text (Maybe Text)
    | ContextStatus ContextSettings
    | ContextCommit ContextSettings
    deriving stock (Eq, Show)

-- | The commands under @context@.
contextCommands :: Parser ContextCommand
contextCommands =
    commands
        [ command
            "init"
            "Create an empty context layer"
            (ContextInit <$> contextSettings)
        , command
            "pin"
            "Show a package's identity; with --identity, pin it: once committed, only pinned packages are accepted"
            ( ContextPin
                <$> contextSettings
                <*> packageDirectory
                <*> optional confirmedIdentity
            )
        , command
            "vault"
            "Record the address expected of a vault's key and declare that key your own"
            ( ContextVault
                <$> contextSettings
                <*> vaultFile
                <*> expectedAddress
                <*> optional vaultLabel
            )
        , command
            "status"
            "Show the context layer, what changed since it was committed, and its pins"
            (ContextStatus <$> contextSettings)
        , command
            "commit"
            "Commit the context layer, so that sign and bundle check use it"
            (ContextCommit <$> contextSettings)
        ]
  where
    packageDirectory =
        setting
            [ argument
            , reader str
            , metavar "DIR"
            , help "Rule set package directory"
            ]
    confirmedIdentity =
        setting
            [ option
            , long "identity"
            , reader (eitherReader identity)
            , metavar "IDENTITY"
            , help
                "Identity the package must have to be recorded (sha256: and 64 lowercase hex digits)"
            ]
    identity text =
        first
            (\why -> "identity: " <> T.unpack why)
            (parsePackageIdentity (T.pack text))
    vaultFile =
        setting
            [ argument
            , reader str
            , metavar "VAULT"
            , help "Vault file; it is not opened"
            ]
    expectedAddress =
        setting
            [ argument
            , reader str
            , metavar "ADDRESS"
            , help "Address expected of the key in the vault"
            ]
    vaultLabel =
        setting
            [ option
            , long "vault-identity"
            , reader str
            , metavar "LABEL"
            , help "Identity inside the vault, when it holds several"
            ]

-- | A point between two writes of a command, at which a test can look.
data WriteStep
    = -- | the new baseline is written and nothing else is
      BaselineWritten
    | -- | the configuration file is replaced, the old baseline not
      -- yet removed
      ConfigurationReplaced
    | -- | @context vault@ has written both files beside their places and
      -- renamed neither
      VaultPrepared
    | -- | @context vault@ has renamed @self.ttl@ and not @context.json@
      OwnKeysWritten
    deriving stock (Eq, Show)

{- | Perform a command: the lines it prints, or the one line of its
refusal, having changed nothing. The invocation names the commands the
lines ask to run.
-}
runContextCommand
    :: String -> ContextCommand -> IO (Either Text [Text])
runContextCommand = runContextCommandWith (const (pure ()))

{- | 'runContextCommand' calling an action at each of the steps of
'WriteStep', so that a test judges what is on disk there.
-}
runContextCommandWith
    :: (WriteStep -> IO ())
    -> String
    -> ContextCommand
    -> IO (Either Text [Text])
runContextCommandWith reached invocation command' =
    tryIOError (runExceptT (run command')) >>= \case
        Left problem ->
            pure (Left ("context refused: " <> visible (T.pack (show problem))))
        Right outcome -> pure outcome
  where
    cwt = T.pack invocation
    run = \case
        ContextInit settings -> initialise cwt settings
        ContextPin settings directory identity ->
            pin cwt settings directory identity
        ContextVault settings vault address label ->
            record reached cwt settings vault address label
        ContextStatus settings ->
            there (layerDirectory settings) >>= status cwt settings
        ContextCommit settings -> commit reached cwt settings

type Run = ExceptT Text IO

{- | Whether anything is at the path; a path that cannot be examined is a
refusal of the command.
-}
there :: FilePath -> Run Bool
there path =
    liftIO (presence path)
        >>= either (throwE . ("context refused: " <>) . visible) pure

{- | Refuse a layer that is, holds or lies in the directory of the
baselines.
-}
refuseOverBaselines :: Text -> ContextSettings -> Run ()
refuseOverBaselines command' settings = do
    apart <- liftIO (keepsBaselinesApart settings)
    unless apart . throwE $
        command'
            <> " refused: the context layer "
            <> shown (layerDirectory settings)
            <> " and the directory of the baselines, "
            <> shown (baselineDirectory settings)
            <> ", must be apart"

shown :: FilePath -> Text
shown = visible . T.pack

initialise :: Text -> ContextSettings -> Run [Text]
initialise cwt settings = do
    present <- there (dropTrailingPathSeparator directory)
    when present . throwE $
        "context init refused: "
            <> shown directory
            <> " is already there and is left as it is"
    refuseOverBaselines "context init" settings
    liftIO $
        createDirectoryAtomically
            directory
            [ (documentFile, renderDocument emptyDocument)
            , (ownKeysFile, "")
            ]
    pure
        [ "context layer created: " <> shown directory
        , "sign and bundle check refuse it until you run "
            <> cwt
            <> " context commit"
        ]
  where
    directory = layerDirectory settings

-- | The layer of the settings, which must be there and be accepted.
acceptedLayer :: Text -> ContextSettings -> Run Layer
acceptedLayer cwt settings = do
    present <- there directory
    unless present . throwE $
        "there is no context layer at "
            <> shown directory
            <> ": run "
            <> cwt
            <> " context init"
    ExceptT (readLayer directory)
  where
    directory = layerDirectory settings

absolutePath :: FilePath -> IO FilePath
absolutePath path =
    dropTrailingPathSeparator . normalise <$> makeAbsolute path

writeDocument :: ContextSettings -> Document -> IO ()
writeDocument settings =
    writeFileAtomically (layerDirectory settings </> documentFile)
        . renderDocument

pin
    :: Text
    -> ContextSettings
    -> FilePath
    -> Maybe PackageIdentity
    -> Run [Text]
pin cwt settings directory confirmed = do
    layer <- acceptedLayer cwt settings
    package <-
        ExceptT $
            first (packageRefusalLine directory)
                <$> loadRuleSetPackage Nothing directory
    let found = packageId package
        called = packageName package
        rendered = renderPackageIdentity
    case confirmed of
        Nothing ->
            pure
                [ "name: " <> visible called
                , "version: " <> visible (packageVersion package)
                , "identity: " <> rendered found
                , "nothing recorded; to pin this package run"
                , "  "
                    <> cwt
                    <> " context pin "
                    <> quoted directory
                    <> " --identity "
                    <> rendered found
                    <> foldMap
                        ((" --context " <>) . quoted)
                        (contextNamed settings)
                ]
        Just identity -> do
            unless (identity == found) . throwE $
                "context pin refused: "
                    <> shown directory
                    <> " has the identity "
                    <> rendered found
                    <> ", not "
                    <> rendered identity
                    <> "; nothing recorded"
            absolute <- liftIO (absolutePath directory)
            let document = layerDocument layer
                new = Pin called identity absolute
                pins = documentPins document
                before = find ((== called) . pinName) pins
                after = case before of
                    Nothing -> pins <> [new]
                    Just _ ->
                        [if pinName p == called then new else p | p <- pins]
            liftIO $
                writeDocument settings document{documentPins = after}
            pure $
                [ "pinned "
                    <> visible called
                    <> " "
                    <> rendered identity
                    <> " from "
                    <> shown absolute
                ]
                    <> [ "replaced "
                        <> rendered (pinIdentity old)
                        <> " from "
                        <> shown (pinDirectory old)
                       | Just old <- [before]
                       , old /= new
                       ]
                    <> ["to use it run " <> cwt <> " context commit"]

{- | Write the two files of a vault record: @self.ttl@ when it changes,
from the old bytes to the new, then @context.json@. Both new files, and
what putting @self.ttl@ back needs, are written whole before the first
rename, so that only renames are left.
-}
recordBoth
    :: (WriteStep -> IO ())
    -> FilePath
    -> Maybe (BS.ByteString, BS.ByteString)
    -> BS.ByteString
    -> IO (Either Text ())
recordBoth reached directory ownChange document =
    staged (directory </> documentFile) document $ \newDocument ->
        case ownChange of
            Nothing -> Right <$> renameStaged newDocument
            Just (before, own) ->
                staged ownPath own $ \newOwn ->
                    staged ownPath before $ \oldOwn -> do
                        reached VaultPrepared
                        renameStaged newOwn
                        second <- tryIOError $ do
                            reached OwnKeysWritten
                            renameStaged newDocument
                        either (putBack oldOwn) (pure . Right) second
  where
    ownPath = directory </> ownKeysFile
    staged path bytes = bracket (stageFile path bytes) discardStaged
    putBack oldOwn problem = do
        back <- tryIOError (renameStaged oldOwn)
        pure . Left $
            "context vault refused: "
                <> visible (T.pack (show problem))
                <> either
                    ( const $
                        "; "
                            <> shown ownPath
                            <> " was changed and could not be put back"
                    )
                    (const "; nothing was changed")
                    back

-- | A word of a command line, quoted when a shell would split or read it.
quoted :: FilePath -> Text
quoted path
    | not (null path) && all plain path = T.pack path
    | otherwise =
        "'" <> T.replace "'" "'\\''" (shown path) <> "'"
  where
    plain c =
        isAsciiLower c
            || isAsciiUpper c
            || isDigit c
            || c `elem` ("./_-+=@:," :: String)

record
    :: (WriteStep -> IO ())
    -> Text
    -> ContextSettings
    -> FilePath
    -> Text
    -> Maybe Text
    -> Run [Text]
record reached cwt settings vault spelled label = do
    address <-
        except $ first ("context vault refused: " <>) (keyAddress spelled)
    keyHash <- case address of
        Addr _ (KeyHashObj (KeyHash hash)) _ -> pure (hashToBytes hash)
        _ ->
            throwE $
                "context vault refused: "
                    <> visible spelled
                    <> " is not an address of a key"
    layer <- acceptedLayer cwt settings
    absolute <- liftIO (absolutePath vault)
    let document = layerDocument layer
        text = addressText address
        new = VaultRecord absolute label text
        same r = recordVault r == absolute && recordLabel r == label
        named =
            shown absolute <> foldMap ((" " <>) . visible) label
    case find same (documentVaults document) of
        Just old
            | recordAddress old == text ->
                pure ["already recorded: " <> named <> " " <> text]
            | otherwise ->
                throwE $
                    "context vault refused: "
                        <> named
                        <> " is recorded with the address "
                        <> visible (recordAddress old)
                        <> ", not "
                        <> text
        Nothing -> do
            own <- except $ declared keyHash text layer
            let after =
                    document
                        { documentVaults = documentVaults document <> [new]
                        }
                ownChange
                    | own == layerOwnBytes layer = Nothing
                    | otherwise = Just (layerOwnBytes layer, own)
            ExceptT $
                recordBoth
                    reached
                    (layerDirectory settings)
                    ownChange
                    (renderDocument after)
            pure
                [ "recorded " <> named <> " " <> text
                , "to use it run " <> cwt <> " context commit"
                ]
  where
    declared keyHash text layer = do
        let before = layerOwnBytes layer
            hex = TE.decodeUtf8 (B16.encode keyHash)
            labels =
                concat
                    [ found
                    | (key, found) <- declaredPaymentKeys (layerOwn layer)
                    , key == hex
                    ]
            missing =
                [ (node <> "_" <> hex, label')
                | (node, label') <-
                    [ ("signer_payer", "signer.payer")
                    , ("signer_payer_address", text)
                    ]
                , label' `notElem` labels
                ]
            after
                | BS.null before =
                    TE.encodeUtf8 (payerOverlay keyHash text)
                | null missing = before
                | otherwise =
                    before
                        <> (if "\n" `BS.isSuffixOf` before then "\n" else "\n\n")
                        <> TE.encodeUtf8 (entitiesOverlay keyHash missing)
        first ("context vault refused: " <>) $
            loadOwnKeys (layerDirectory settings </> ownKeysFile) after
                >>= refuseMalformed
        pure after

status :: Text -> ContextSettings -> Bool -> Run [Text]
status cwt settings present
    | not present =
        pure $
            [ "no context layer at "
                <> shown directory
                <> ": "
                <> cwt
                <> " context init creates one"
            ]
                <> [ "context-identity "
                    <> renderPackageIdentity identity
                    <> " is committed: restore the layer or remove it"
                   | Just identity <- [contextCommitted settings]
                   ]
    | otherwise = do
        layer <- ExceptT (readLayer directory)
        baseline <- committedBaseline settings
        let state = layerState (contextCommitted settings) baseline layer
            document = layerDocument layer
        packages <- liftIO (mapM pinLine (documentPins document))
        pure $
            ["context layer: " <> shown directory]
                <> stateLines layer state
                <> packages
                <> map recordLine (documentVaults document)
                <> [ "reserved, not read: "
                    <> T.intercalate
                        ", "
                        (map fst (documentReserved document))
                   | not (null (documentReserved document))
                   ]
                <> unusedLines layer
  where
    directory = layerDirectory settings
    stateLines layer = \case
        NeverCommitted -> ["state: never committed"]
        Committed ->
            [ "state: committed "
                <> renderPackageIdentity (layerIdentity layer)
            ]
        Changed identity changes ->
            ( "state: changed since "
                <> renderPackageIdentity identity
                <> " was committed"
            )
                : maybe
                    ["  the changed files cannot be named: there is no baseline"]
                    (map (("  " <>) . changeLine) . changesLines)
                    changes
    recordLine r =
        "vault: "
            <> shown (recordVault r)
            <> foldMap ((" " <>) . visible) (recordLabel r)
            <> " "
            <> visible (recordAddress r)

changeLine :: (Text, Text) -> Text
changeLine (word, path) = word <> ": " <> path

unusedLines :: Layer -> [Text]
unusedLines = map (("not used: " <>) . shown) . layerUnused

pinLine :: Pin -> IO Text
pinLine p = do
    state <-
        presence (pinDirectory p) >>= \case
            Left why -> pure (visible why)
            Right False -> pure "not there"
            Right True ->
                packageIdentity (pinDirectory p) >>= \case
                    Right found
                        | found == pinIdentity p -> pure "there"
                        | otherwise ->
                            pure ("changed, it is " <> renderPackageIdentity found)
                    Left _ -> pure "not there as a package that can be read"
    pure $
        "package: "
            <> visible (pinName p)
            <> " "
            <> shown (pinDirectory p)
            <> " "
            <> renderPackageIdentity (pinIdentity p)
            <> ": "
            <> state

-- | The files of the baseline of the committed identity, when both are.
committedBaseline
    :: ContextSettings -> Run (Maybe Baseline)
committedBaseline settings =
    maybe
        (pure Nothing)
        (ExceptT . readBaseline settings)
        (contextCommitted settings)

commit
    :: (WriteStep -> IO ())
    -> Text
    -> ContextSettings
    -> Run [Text]
commit reached cwt settings = do
    refuseConfigurationInside
    refuseOverBaselines "context commit" settings
    layer <- acceptedLayer cwt settings
    baseline <- committedBaseline settings
    let identity = layerIdentity layer
        committed = contextCommitted settings
        changes
            | isNothing committed =
                Just (map ((,) "added" . shown) files)
            | otherwise = case layerState committed baseline layer of
                Changed _ found -> changesLines <$> found
                _ -> Just []
        files = Map.keys (layerListing layer)
    if committed == Just identity
        then
            pure
                [ "the context layer "
                    <> shown (layerDirectory settings)
                    <> " is as committed, "
                    <> renderPackageIdentity identity
                    <> ": nothing written"
                ]
        else do
            store layer committed
            pure $
                maybe
                    ["the changed files cannot be named: there is no baseline"]
                    (map changeLine)
                    changes
                    <> unusedLines layer
                    <> ["committed " <> renderPackageIdentity identity]
  where
    configuration = contextConfigFile settings
    refuseConfigurationInside = do
        inside <- liftIO $ do
            layer <- canonicalizePath (layerDirectory settings)
            target <- canonicalizePath configuration
            pure (splitDirectories layer `isPrefixOf` splitDirectories target)
        when inside . throwE $
            "context commit refused: the configuration file "
                <> shown configuration
                <> " is inside the context layer"
    -- every way the identity cannot be written ends with the line to add
    store layer committed = do
        let identity = layerIdentity layer
            addIt why =
                "context commit refused: "
                    <> why
                    <> " "
                    <> shown configuration
                    <> "; add the line "
                    <> TE.decodeUtf8 (configurationLine identity)
        written <-
            liftIO . tryIOError . runExceptT $
                write layer committed identity addIt
        either (const (throwE (addIt "cannot write"))) except written
    write layer committed identity addIt = do
        let baseline = baselinePath settings identity
        target <- liftIO (configurationTarget configuration)
        present <- there target
        old <- liftIO $ if present then BS.readFile target else pure ""
        new <-
            maybe
                (throwE (addIt "the line cannot be set safely in"))
                pure
                (setConfigurationLine identity old)
        writable <- liftIO (writableTarget target)
        unless writable $ throwE (addIt "cannot write")
        liftIO $ do
            createDirectoryIfMissing True (takeDirectory baseline)
            writeFileAtomically baseline (listingBytes (layerListing layer))
            ( do
                    createDirectoryIfMissing True (takeDirectory target)
                    reached BaselineWritten
                    writeFileAtomically target new
                )
                `catchIOError` \problem -> do
                    removeFile baseline
                    ioError problem
            reached ConfigurationReplaced
            forM_ committed $ \previous ->
                removeFile (baselinePath settings previous)
                    `catchIOError` const (pure ())
