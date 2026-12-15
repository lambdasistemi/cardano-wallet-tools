{- |
Module      : Cardano.Wallet.Tools.Wallet.Witnesses
Description : Writing the witness files of a bundle, all or none
License     : Apache-2.0

Every witness file is created exclusively, with the mode of public data,
and a failure at any point after the first file was made goes through one
rollback: it removes what this call wrote, and only that, by the identity
of the file it made (device and inode), never a file that someone else put
at the name since. A rollback that cannot remove a file says so, naming
each file left on disk, and the refusal is then not "nothing was written".

Accepted limit: between the check of the identity and the removal there is a
window, and a program that replaces a witness file in it may have its
replacement removed. A file whose identity cannot be read is not removed at
all: it is named as left behind.
-}
module Cardano.Wallet.Tools.Wallet.Witnesses
    ( writeWitnessFiles
    , writeWitnessFilesWith
    ) where

import Control.Exception (IOException, try)
import Control.Monad (forM, unless, void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (intercalate)
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory
    ( createDirectoryIfMissing
    , doesDirectoryExist
    , removeDirectory
    )
import System.IO (hClose)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files
    ( FileStatus
    , deviceID
    , fileID
    , getFdStatus
    , getSymbolicLinkStatus
    , groupReadMode
    , otherReadMode
    , ownerReadMode
    , ownerWriteMode
    , removeLink
    , unionFileModes
    )
import System.Posix.IO
    ( OpenFileFlags (..)
    , OpenMode (WriteOnly)
    , closeFd
    , defaultFileFlags
    , fdToHandle
    , openFd
    )
import System.Posix.Types (Fd)

{- | Create the files in the directory, in order, each from the action that
gives its bytes when its turn comes; the paths written, or the refusal.
The directory is made if it is not there, and removed again when this
call made it and a refusal leaves nothing in it.
-}
writeWitnessFiles
    :: FilePath
    -> [(FilePath, IO ByteString)]
    -> IO (Either Text [FilePath])
writeWitnessFiles = writeWitnessFilesWith getFdStatus

{- | The same, with the way the identity of a file just made is read given: a
file whose identity cannot be read is never removed, since it cannot be
known to be the one that was made; it is named as left behind.
-}
writeWitnessFilesWith
    :: (Fd -> IO FileStatus)
    -> FilePath
    -> [(FilePath, IO ByteString)]
    -> IO (Either Text [FilePath])
writeWitnessFilesWith identityOf directory files = do
    existed <- doesDirectoryExist directory
    made <- try (createDirectoryIfMissing True directory)
    case made of
        Left (_ :: IOException) ->
            pure
                ( Left
                    ( "cannot write the witness directory: "
                        <> T.pack directory
                    )
                )
        Right () -> go existed [] files
  where
    go _ done [] = pure (Right (map fst (reverse done)))
    go existed done ((path, content) : rest) = do
        bytes <- try content
        outcome <- case bytes of
            Left (_ :: IOException) ->
                pure (Left (unwritten path, []))
            Right ok -> writeOne identityOf path ok
        case outcome of
            Right made -> go existed (made : done) rest
            Left (reason, leftOwn) -> do
                left <- rollback existed done leftOwn
                pure . Left $
                    if null left
                        then reason
                        else
                            reason
                                <> "; these witness files were written and could not be removed: "
                                <> T.pack (intercalate ", " left)
    rollback existed done leftOwn = do
        leftEarlier <- concat <$> forM done (uncurry leftIfKept)
        let left = leftEarlier <> leftOwn
        unless (existed || not (null left)) . void $
            try @IOException (removeDirectory directory)
        pure left
    leftIfKept p s = do
        gone <- removeIfOurs p s
        pure [p | not gone]

unwritten :: FilePath -> Text
unwritten path = "cannot write the witness file: " <> T.pack path

{- | One witness file made exclusively: its path and the identity of the
file made, or the reason it was not, and the path left on disk when what
was made could not be removed.
-}
writeOne
    :: (Fd -> IO FileStatus)
    -> FilePath
    -> ByteString
    -> IO (Either (Text, [FilePath]) (FilePath, FileStatus))
writeOne identityOf path bytes = do
    opened <-
        try
            ( openFd
                path
                WriteOnly
                defaultFileFlags
                    { exclusive = True
                    , creat = Just mode
                    , nofollow = True
                    }
            )
    case opened of
        Left (_ :: IOException) -> do
            taken <- exists
            pure . Left $
                ( if taken
                    then "the witness file already exists: " <> T.pack path
                    else unwritten path
                , []
                )
        Right fd -> do
            -- the file is there from here on: whatever fails removes it
            identity <- try (identityOf fd)
            case identity of
                Left (_ :: IOException) -> do
                    -- not known to be the file this call made: left alone, and named
                    void (try @IOException (closeFd fd))
                    pure (Left (unwritten path, [path]))
                Right made -> do
                    written <-
                        try $ do
                            handle <- fdToHandle fd
                            BS.hPut handle bytes
                            hClose handle
                    case written of
                        Right () -> pure (Right (path, made))
                        Left (_ :: IOException) -> do
                            void (try @IOException (closeFd fd))
                            gone <- removeIfOurs path made
                            pure (Left (unwritten path, [path | not gone]))
  where
    mode =
        ownerReadMode
            `unionFileModes` ownerWriteMode
            `unionFileModes` groupReadMode
            `unionFileModes` otherReadMode
    exists =
        either (\(_ :: IOException) -> False) (const True)
            <$> try (getSymbolicLinkStatus path)

{- | Remove the file at the path when it is still the file that was made
there; true when nothing of what was made remains.
-}
removeIfOurs :: FilePath -> FileStatus -> IO Bool
removeIfOurs path made = do
    now <- try (getSymbolicLinkStatus path)
    case now of
        Left (e :: IOException) -> pure (isDoesNotExistError e)
        Right status
            | deviceID status == deviceID made
                && fileID status == fileID made ->
                either (\(_ :: IOException) -> False) (const True)
                    <$> try (removeLink path)
            | otherwise -> pure True
