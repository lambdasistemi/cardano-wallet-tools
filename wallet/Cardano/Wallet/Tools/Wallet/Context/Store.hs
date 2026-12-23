{- |
Module      : Cardano.Wallet.Tools.Wallet.Context.Store
Description : What the context commands write, and how
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

Every file is written beside its target and renamed over it, so that a
reader finds the old bytes or the new ones. The one line cwt sets in the
wallet configuration file is set in the text of the file, and the result
is accepted only when it reads as the old configuration with that one
key.
-}
module Cardano.Wallet.Tools.Wallet.Context.Store
    ( presence
    , writeFileAtomically
    , Staged
    , stageFile
    , renameStaged
    , discardStaged
    , createDirectoryAtomically
    , configurationTarget
    , writableTarget
    , configurationKey
    , configurationLine
    , setConfigurationLine
    , yamlObject
    ) where

import Cardano.Tx.RuleSet
    ( PackageIdentity
    , renderPackageIdentity
    )
import Control.Exception (onException)
import Control.Monad (forM_)
import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.List (find)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Yaml qualified as Yaml
import Foreign.C.Error (Errno (..), eNOTDIR)
import GHC.IO.Exception (IOException (..))
import System.Directory
    ( canonicalizePath
    , createDirectoryIfMissing
    , removeDirectoryRecursive
    , removeFile
    , renameDirectory
    , renameFile
    )
import System.FilePath
    ( dropTrailingPathSeparator
    , takeDirectory
    , takeFileName
    , (</>)
    )
import System.IO (hClose, openBinaryTempFileWithDefaultPermissions)
import System.IO.Error
    ( catchIOError
    , isDoesNotExistError
    , tryIOError
    )
import System.Posix.Files
    ( fileAccess
    , fileMode
    , getFileStatus
    , getSymbolicLinkStatus
    , isSymbolicLink
    , setFileMode
    )
import System.Posix.IO
    ( OpenMode (ReadOnly)
    , closeFd
    , defaultFileFlags
    , openFd
    )
import System.Posix.Temp (mkdtemp)
import System.Posix.Unistd (fileSynchronise)

{- | Whether anything is at the path, a symbolic link included, or why
that cannot be told. Absent means one thing only: nothing has the name,
also where a directory of the path is a plain file or a device, below
which nothing can have one. A refused permission, any other failure, and a
directory of the path that is a link with no target are refusals that name
the path.
-}
presence :: FilePath -> IO (Either Text Bool)
presence path =
    tryIOError (getSymbolicLinkStatus path) >>= \case
        Right _ -> pure (Right True)
        Left problem
            | isDoesNotExistError problem || underFile problem ->
                below (takeDirectory path)
            | otherwise -> pure (unexamined (show problem))
  where
    underFile problem =
        (Errno <$> ioe_errno problem) == Just eNOTDIR
    unexamined why =
        Left (T.pack path <> " cannot be examined: " <> T.pack why)
    below parent
        | parent == path = pure (Right False)
        | otherwise =
            tryIOError (getFileStatus parent) >>= \case
                Right _ -> pure (Right False)
                Left _ ->
                    presence parent >>= \case
                        Right False -> pure (Right False)
                        Right True ->
                            pure . unexamined $
                                parent <> " does not lead to a directory"
                        Left why -> pure (Left why)

{- | Replace a file, or create it: the bytes are written and synchronised
beside it, with the mode it has, and renamed over it.
-}
writeFileAtomically :: FilePath -> ByteString -> IO ()
writeFileAtomically path bytes = do
    staged <- stageFile path bytes
    renameStaged staged `onException` discardStaged staged

-- | A file written beside its target, waiting to be renamed over it.
data Staged = Staged FilePath FilePath

{- | Write and synchronise the bytes beside the target, with the mode the
target has. Only the rename of 'renameStaged' is left to do.
-}
stageFile :: FilePath -> ByteString -> IO Staged
stageFile path bytes = do
    mode <- either (const Nothing) (Just . fileMode) <$> existing
    (temporary, handle) <-
        openBinaryTempFileWithDefaultPermissions
            (takeDirectory path)
            ("." <> takeFileName path <> ".new")
    ( do
            -- the mode first: no byte is readable by more than the target was
            forM_ mode (setFileMode temporary)
            BS.hPut handle bytes
            hClose handle
            synchronise temporary
            pure (Staged temporary path)
        )
        `onException` (hClose handle >> quietly (removeFile temporary))
  where
    existing = tryIOError (getFileStatus path)
    synchronise file = do
        fd <- openFd file ReadOnly defaultFileFlags
        fileSynchronise fd
        closeFd fd

-- | Put a staged file in the place of its target.
renameStaged :: Staged -> IO ()
renameStaged (Staged temporary target) = renameFile temporary target

-- | Remove a staged file that was not renamed; nothing when it was.
discardStaged :: Staged -> IO ()
discardStaged (Staged temporary _) = quietly (removeFile temporary)

{- | Create a directory with these files in it, whole: it is made beside
its place and renamed into it.
-}
createDirectoryAtomically
    :: FilePath -> [(FilePath, ByteString)] -> IO ()
createDirectoryAtomically directory files = do
    let target = dropTrailingPathSeparator directory
        parent = takeDirectory target
    createDirectoryIfMissing True parent
    temporary <- mkdtemp (parent </> ".context-")
    ( do
            forM_ files $ \(name, bytes) ->
                writeFileAtomically (temporary </> name) bytes
            renameDirectory temporary target
        )
        `onException` quietly (removeDirectoryRecursive temporary)

quietly :: IO () -> IO ()
quietly action = action `catchIOError` const (pure ())

-- | The file a configuration path is written to: what a link points at.
configurationTarget :: FilePath -> IO FilePath
configurationTarget path =
    tryIOError (getSymbolicLinkStatus path) >>= \case
        Right status | isSymbolicLink status -> canonicalizePath path
        _ -> pure path

{- | Whether a file can be replaced: it and its directory may be written.
A file that is not there can be, as far as this can tell; one that cannot
be examined cannot.
-}
writableTarget :: FilePath -> IO Bool
writableTarget path =
    presence path >>= \case
        Left _ -> pure False
        Right False -> pure True
        Right True -> do
            file <- fileAccess path False True False
            directory <- fileAccess (takeDirectory path) False True False
            pure (file && directory)

-- | The key cwt sets in the wallet configuration file.
configurationKey :: Text
configurationKey = "context-identity"

-- | The line that sets the committed identity.
configurationLine :: PackageIdentity -> ByteString
configurationLine identity =
    TE.encodeUtf8 configurationKey
        <> ": "
        <> TE.encodeUtf8 (renderPackageIdentity identity)

{- | The keys and values of a configuration file, none for a document with
nothing in it, or nothing when it is not a configuration.
-}
yamlObject :: ByteString -> Maybe (KeyMap.KeyMap Value)
yamlObject bytes = case Yaml.decodeEither' bytes of
    Right Null -> Just KeyMap.empty
    Right (Object o) -> Just o
    _ -> Nothing

{- | The configuration file with the committed identity set and every other
byte kept: the value of the top-level line that has the key is replaced,
or the line is added at the end. Nothing when neither gives a file that
reads as the old one with that key alone changed.
-}
setConfigurationLine
    :: PackageIdentity -> ByteString -> Maybe ByteString
setConfigurationLine identity old = do
    before <- yamlObject old
    let key = Key.fromText configurationKey
        wanted =
            KeyMap.insert
                key
                (String (renderPackageIdentity identity))
                before
        replacements = reverse (replaced [] (linesKept old))
        appended = [atEnd | not (KeyMap.member key before)]
    find ((== Just wanted) . yamlObject) (replacements <> appended)
  where
    replaced done = \case
        [] -> []
        line : rest ->
            mapMaybe
                (fmap (whole done rest) . replacedLine line)
                ["", "\"", "'"]
                <> replaced (done <> [line]) rest
    whole done rest line = BS.concat (done <> [line] <> rest)
    replacedLine line quote = do
        let spelled = quote <> TE.encodeUtf8 configurationKey <> quote <> ":"
        afterKey <- BS.stripPrefix spelled line
        let (value, end) = BC.break (`elem` ['\r', '\n']) afterKey
        if BS.null value || BC.head value `elem` [' ', '\t']
            then
                Just $
                    spelled
                        <> " "
                        <> TE.encodeUtf8 (renderPackageIdentity identity)
                        <> comment value
                        <> end
            else Nothing
    comment value =
        case [ i
             | i <- BC.elemIndices '#' value
             , i > 0
             , BC.index value (i - 1) `elem` [' ', '\t']
             ] of
            [] -> ""
            i : _ ->
                let (before, after) = BS.splitAt i value
                in  BC.takeWhileEnd (`elem` [' ', '\t']) before <> after
    atEnd = old <> separator <> configurationLine identity <> newline
    newline
        | "\r\n" `BS.isInfixOf` old = "\r\n"
        | otherwise = "\n"
    separator
        | BS.null old || "\n" `BS.isSuffixOf` old = ""
        | otherwise = newline

-- | The lines of a file, each with its end.
linesKept :: ByteString -> [ByteString]
linesKept bytes
    | BS.null bytes = []
    | otherwise = case BC.elemIndex '\n' bytes of
        Nothing -> [bytes]
        Just i ->
            let (line, rest) = BS.splitAt (i + 1) bytes
            in  line : linesKept rest
