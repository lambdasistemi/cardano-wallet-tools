{- |
Module      : Cardano.Wallet.Tools.Wallet.WitnessFilesSpec
Description : Witness files are written all or none, and a rollback says what it left
License     : Apache-2.0

The files are made exclusively; a failure after the first one goes
through one rollback that removes what the call made and nothing that
someone else put at the name, and a rollback that cannot remove a file
names it instead of saying that nothing was written. The failing writes
are real: a directory that loses its write permission between two files,
a name that cannot be made, an action that cannot give its bytes.
-}
module Cardano.Wallet.Tools.Wallet.WitnessFilesSpec (spec) where

import Cardano.Wallet.Tools.Wallet.Witnesses
    ( writeWitnessFiles
    , writeWitnessFilesWith
    )
import Control.Exception (finally)
import Data.Bits ((.&.))
import Data.ByteString qualified as BS
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List (isInfixOf, sort)
import Data.Text qualified as T
import Support.Vault (withTempDir)
import System.Directory
    ( doesDirectoryExist
    , doesPathExist
    , listDirectory
    , renameFile
    )
import System.FilePath ((</>))
import System.Posix.Files
    ( fileMode
    , getFdStatus
    , getFileStatus
    , setFileMode
    )
import System.Posix.User (getEffectiveUserID)
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.WitnessFiles: all the files or none, and what a rollback leaves"
        $ do
            it
                "writes every file in order, readable by all and writable by its owner"
                $ withTempDir "witnesses"
                $ \dir -> do
                    let files = [(dir </> "a", pure "one"), (dir </> "b", pure "two")]
                    writeWitnessFiles dir files
                        `shouldReturn` Right [dir </> "a", dir </> "b"]
                    BS.readFile (dir </> "a") `shouldReturn` "one"
                    BS.readFile (dir </> "b") `shouldReturn` "two"
                    mode <- fileMode <$> getFileStatus (dir </> "a")
                    (mode .&. 0o777) `shouldBe` 0o644

            it
                "removes the first file when the second cannot be made, and says nothing was left"
                $ withTempDir "witnesses"
                $ \dir -> do
                    let files =
                            [ (dir </> "a", pure "one")
                            , (dir </> "missing" </> "b", pure "two")
                            ]
                    result <- writeWitnessFiles dir files
                    result
                        `shouldSatisfy` isRefusal (not . isInfixOf "could not be removed")
                    listDirectory dir `shouldReturn` []

            it
                "removes the directory it made, when a refusal leaves nothing in it"
                $ withTempDir "witnesses"
                $ \dir -> do
                    let out = dir </> "out"
                        files =
                            [ (out </> "a", pure "one")
                            , (out </> "missing" </> "b", pure "two")
                            ]
                    result <- writeWitnessFiles out files
                    result `shouldSatisfy` isRefusal (const True)
                    doesDirectoryExist out `shouldReturn` False

            it
                "a second action that cannot give its bytes is a refusal that removes the first"
                $ withTempDir "witnesses"
                $ \dir -> do
                    let files =
                            [ (dir </> "a", pure "one")
                            , (dir </> "b", ioError (userError "no bytes"))
                            ]
                    result <- writeWitnessFiles dir files
                    result
                        `shouldSatisfy` isRefusal (not . isInfixOf "could not be removed")
                    listDirectory dir `shouldReturn` []

            it "never removes a file that someone else put at the name since" $
                withTempDir "witnesses" $ \dir -> do
                    let theirs = dir </> "a"
                        files =
                            [ (theirs, pure "mine")
                            ,
                                ( dir </> "missing" </> "b"
                                , do
                                    -- another writer replaces the file before the failure
                                    BS.writeFile (dir </> "elsewhere") "theirs"
                                    renameFile (dir </> "elsewhere") theirs
                                    pure "two"
                                )
                            ]
                    result <- writeWitnessFiles dir files
                    result `shouldSatisfy` isRefusal (const True)
                    BS.readFile theirs `shouldReturn` "theirs"

            it
                "names each file it could not remove, when the directory lost its write permission"
                $ withTempDir "witnesses"
                $ \dir -> do
                    root <- (== 0) <$> getEffectiveUserID
                    if root
                        then pendingWith "the suite runs as root, which ignores permissions"
                        else do
                            let files =
                                    [ (dir </> "a", pure "one")
                                    ,
                                        ( dir </> "b"
                                        , do
                                            setFileMode dir 0o500
                                            pure "two"
                                        )
                                    ]
                            result <-
                                writeWitnessFiles dir files
                                    `finally` setFileMode dir 0o700
                            result
                                `shouldSatisfy` isRefusal
                                    ( \message ->
                                        "could not be removed" `isInfixOf` message
                                            && (dir </> "a") `isInfixOf` message
                                    )
                            doesPathExist (dir </> "a") `shouldReturn` True
                            sort <$> listDirectory dir `shouldReturn` ["a"]

            it
                "never removes a file whose identity it cannot read, and names it, after removing the one before"
                $ withTempDir "witnesses"
                $ \dir -> do
                    calls <- newIORef (0 :: Int)
                    let identityOf fd = do
                            n <- atomicModifyIORef' calls (\k -> (k + 1, k))
                            -- the second file is made, and its identity is unreadable
                            if n == 0 then getFdStatus fd else ioError (userError "no identity")
                        files =
                            [ (dir </> "a", pure "one")
                            , (dir </> "b", pure "two")
                            ]
                    result <- writeWitnessFilesWith identityOf dir files
                    result
                        `shouldSatisfy` isRefusal
                            ( \message ->
                                "could not be removed" `isInfixOf` message
                                    && (dir </> "b") `isInfixOf` message
                                    && not ((dir </> "a") `isInfixOf` message)
                            )
                    -- the first, whose identity was read, is removed; the second is left
                    sort <$> listDirectory dir `shouldReturn` ["b"]
  where
    isRefusal :: (String -> Bool) -> Either T.Text [FilePath] -> Bool
    isRefusal ok = \case
        Left message -> ok (T.unpack message)
        Right _ -> False
