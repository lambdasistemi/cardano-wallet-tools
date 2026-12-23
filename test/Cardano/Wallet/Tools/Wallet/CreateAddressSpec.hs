{- |
Module      : Cardano.Wallet.Tools.Wallet.CreateAddressSpec
Description : create makes a vault and prints its address; address prints it again
License     : Apache-2.0

The address a command prints is compared with the one the ledger's own
address construction gives for the key that stock @age@ finds in the
vault, so no expected value is typed and the check cannot agree with a
wrong key by construction.
-}
module Cardano.Wallet.Tools.Wallet.CreateAddressSpec (spec) where

import Cardano.Wallet.Tools.Ledger.Bundle (Bundle (..))
import Cardano.Wallet.Tools.Ledger.Bundle qualified as Bundle
import Codec.Binary.Bech32 qualified as Bech32
import Control.Monad (forM_)
import Data.Aeson (Value (..), eitherDecodeStrict)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.Either (fromLeft)
import Data.List (isInfixOf)
import Data.List.NonEmpty (toList)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Support.Ledger (fixedKey)
import Support.Offline
import Support.Vault (ageDecrypt, publicOf, withTempDir)
import Support.Wallet
import System.Directory (doesPathExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files
    ( createSymbolicLink
    , fileMode
    , getFileStatus
    )
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.CreateAddress: a vault and its address"
        $ do
            describe "create" $ do
                forM_ [(42, "addr_test1", 0x60), (764824073, "addr1", 0x61)] $
                    \(magic', prefix, header) ->
                        it
                            ( "prints the enterprise address of the key in the vault for magic "
                                <> show (magic' :: Int)
                            )
                            $ withTempDir "create"
                            $ \dir -> do
                                let vault = dir </> "new.age"
                                run <-
                                    cwtOn
                                        dir
                                        [ "create"
                                        , "--out"
                                        , vault
                                        , "--network-magic"
                                        , show magic'
                                        , "--passphrase-fd"
                                        , "3"
                                        ]
                                runExit run `shouldBe` ExitSuccess
                                runErr run `shouldBe` ""
                                secret <- keyInside vault
                                length (lines (runOut run)) `shouldBe` 1
                                lines (runOut run)
                                    `shouldBe` [ T.unpack
                                                    ( expectedAddress
                                                        (fromIntegral magic')
                                                        (publicOf secret)
                                                    )
                                               ]
                                take (length (prefix :: String)) (runOut run) `shouldBe` prefix
                                addressHeader (runOut run) `shouldBe` Just (header :: Int)
                it
                    "makes the vault private to its owner, and prints and writes no key byte"
                    $ withTempDir "create"
                    $ \dir -> do
                        let vault = dir </> "new.age"
                        run <-
                            cwtOn
                                dir
                                [ "create"
                                , "--out"
                                , vault
                                , "--network-magic"
                                , "42"
                                , "--passphrase-fd"
                                , "3"
                                ]
                        runExit run `shouldBe` ExitSuccess
                        mode <- fileMode <$> getFileStatus vault
                        (mode .&. 0o777) `shouldBe` 0o600
                        secret <- keyInside vault
                        let hex = BC.unpack (B16.encode secret)
                        runOut run `shouldSatisfy` (not . isInfixOf hex)
                        runErr run `shouldSatisfy` (not . isInfixOf hex)
                        raw <- BS.readFile vault
                        BS.isInfixOf secret raw `shouldBe` False
                it "makes a different key each time" $
                    withTempDir "create" $ \dir -> do
                        a <-
                            cwtOn
                                dir
                                [ "create"
                                , "--out"
                                , dir </> "a.age"
                                , "--network-magic"
                                , "42"
                                , "--passphrase-fd"
                                , "3"
                                ]
                        b <-
                            cwtOn
                                dir
                                [ "create"
                                , "--out"
                                , dir </> "b.age"
                                , "--network-magic"
                                , "42"
                                , "--passphrase-fd"
                                , "3"
                                ]
                        c <-
                            cwtOn
                                dir
                                [ "create"
                                , "--out"
                                , dir </> "c.age"
                                , "--network-magic"
                                , "42"
                                , "--passphrase-fd"
                                , "3"
                                ]
                        map runExit [a, b, c] `shouldBe` replicate 3 ExitSuccess
                        let addresses = map runOut [a, b, c]
                        length (nubOrd addresses) `shouldBe` 3
                it
                    "refuses an existing path with its own status, and leaves it as it was"
                    $ withTempDir "create"
                    $ \dir -> do
                        let vault = dir </> "taken.age"
                        BS.writeFile vault "an existing wallet"
                        run <-
                            cwtOn
                                dir
                                [ "create"
                                , "--out"
                                , vault
                                , "--network-magic"
                                , "42"
                                , "--passphrase-fd"
                                , "3"
                                ]
                        runExit run `shouldBe` ExitFailure 23
                        runOut run `shouldBe` ""
                        runErr run `shouldSatisfy` isInfixOf vault
                        BS.readFile vault `shouldReturn` "an existing wallet"
                it
                    "refuses a symbolic link at the path, and writes nothing through it"
                    $ withTempDir "create"
                    $ \dir -> do
                        let vault = dir </> "link.age"
                            target = dir </> "target"
                        createSymbolicLink target vault
                        run <-
                            cwtOn
                                dir
                                [ "create"
                                , "--out"
                                , vault
                                , "--network-magic"
                                , "42"
                                , "--passphrase-fd"
                                , "3"
                                ]
                        runExit run `shouldBe` ExitFailure 23
                        runOut run `shouldBe` ""
                        doesPathExist target `shouldReturn` False

            describe "address" $ do
                it "prints exactly what create printed, for the same magic" $
                    withTempDir "address" $ \dir -> do
                        let vault = dir </> "v.age"
                        made <-
                            cwtOn
                                dir
                                [ "create"
                                , "--out"
                                , vault
                                , "--network-magic"
                                , "42"
                                , "--passphrase-fd"
                                , "3"
                                ]
                        shown <-
                            cwtOn
                                dir
                                [ "address"
                                , "--signing-key-vault"
                                , vault
                                , "--network-magic"
                                , "42"
                                , "--passphrase-fd"
                                , "3"
                                ]
                        runExit shown `shouldBe` ExitSuccess
                        runErr shown `shouldBe` ""
                        runOut shown `shouldBe` runOut made
                it "prints the address for the magic given, from the same vault" $
                    withTempDir "address" $ \dir -> do
                        let vault = dir </> "v.age"
                        _ <-
                            cwtOn
                                dir
                                [ "create"
                                , "--out"
                                , vault
                                , "--network-magic"
                                , "42"
                                , "--passphrase-fd"
                                , "3"
                                ]
                        secret <- keyInside vault
                        forM_ [42, 764824073, 1] $ \magic' -> do
                            run <-
                                cwtOn
                                    dir
                                    [ "address"
                                    , "--signing-key-vault"
                                    , vault
                                    , "--network-magic"
                                    , show (magic' :: Int)
                                    , "--passphrase-fd"
                                    , "3"
                                    ]
                            runExit run `shouldBe` ExitSuccess
                            runOut run
                                `shouldBe` T.unpack
                                    (expectedAddress (fromIntegral magic') (publicOf secret))
                                    <> "\n"
                it
                    "opens a vault Singular wrote, to the address its bundle names as signer"
                    $ withTempDir "address"
                    $ \dir -> do
                        let vault = dir </> "singular.age"
                        key <- singularKey
                        writeVaultFrom vault secretText key
                        bundle <- singularBundle
                        signer <- case Bundle.decodeBundle bundle of
                            Right b -> pure (T.unpack (headOf (toList (bundleSigners b))))
                            Left refusal -> fail (show refusal)
                        run <-
                            cwtOn
                                dir
                                [ "address"
                                , "--signing-key-vault"
                                , vault
                                , "--network-magic"
                                , "42"
                                , "--passphrase-fd"
                                , "3"
                                ]
                        runExit run `shouldBe` ExitSuccess
                        runOut run `shouldBe` signer <> "\n"
                it "prints the address of a plaintext key file, with no passphrase" $
                    do
                        secret <- singularSecret
                        run <-
                            cwtWith
                                []
                                "/dev/null"
                                [ "address"
                                , "--signing-key"
                                , "test/fixtures/bundle/singular-registry-create.skey"
                                , "--network-magic"
                                , "42"
                                ]
                        runExit run `shouldBe` ExitSuccess
                        runOut run
                            `shouldBe` T.unpack (expectedAddress 42 (publicOf secret)) <> "\n"
                it
                    "refuses a wrong passphrase with its own status and prints no address"
                    $ withTempDir "address"
                    $ \dir -> do
                        let vault = dir </> "v.age"
                        _ <-
                            cwtOn
                                dir
                                [ "create"
                                , "--out"
                                , vault
                                , "--network-magic"
                                , "42"
                                , "--passphrase-fd"
                                , "3"
                                ]
                        wrong <- passphraseFile dir "not the passphrase"
                        run <-
                            cwtWith
                                []
                                wrong
                                [ "address"
                                , "--signing-key-vault"
                                , vault
                                , "--network-magic"
                                , "42"
                                , "--passphrase-fd"
                                , "3"
                                ]
                        runExit run `shouldBe` ExitFailure 24
                        runOut run `shouldBe` ""
                        runErr run
                            `shouldSatisfy` isInfixOf
                                ( "cannot open the vault "
                                    <> vault
                                    <> ": the passphrase does not open it"
                                )
                it "refuses a vault that is not there with its own status" $
                    withTempDir "address" $ \dir -> do
                        run <-
                            cwtOn
                                dir
                                [ "address"
                                , "--signing-key-vault"
                                , dir </> "none.age"
                                , "--network-magic"
                                , "42"
                                , "--passphrase-fd"
                                , "3"
                                ]
                        runExit run `shouldBe` ExitFailure 24
                        runOut run `shouldBe` ""
                        runErr run `shouldSatisfy` isInfixOf "none.age"

            describe "vaults of both writers" $ do
                it
                    "a vault of cwt holds the envelope Singular's reader takes: type, and 5820 and 32 bytes"
                    $ withTempDir "compat"
                    $ \dir -> do
                        let vault = dir </> "v.age"
                        _ <-
                            cwtOn
                                dir
                                [ "create"
                                , "--out"
                                , vault
                                , "--network-magic"
                                , "42"
                                , "--passphrase-fd"
                                , "3"
                                ]
                        plaintext <- plaintextOf vault
                        case eitherDecodeStrict plaintext of
                            Right (Object o) -> do
                                KeyMap.lookup "type" o
                                    `shouldBe` Just (String "PaymentSigningKeyShelley_ed25519")
                                case KeyMap.lookup "cborHex" o of
                                    Just (String hex) -> do
                                        T.take 4 hex `shouldBe` "5820"
                                        T.length hex `shouldBe` 4 + 64
                                    other -> expectationFailure (show other)
                            other ->
                                expectationFailure (show (fromLeft "not an object" other))
                it
                    "a vault of Singular signs and shows its address in cwt, and so does one of cwt"
                    $ withTempDir "compat"
                    $ \dir -> do
                        let theirs = dir </> "theirs.age"
                            ours = dir </> "ours.age"
                        writeVaultOf theirs fixedKey
                        _ <-
                            cwtOn
                                dir
                                [ "create"
                                , "--out"
                                , ours
                                , "--network-magic"
                                , "42"
                                , "--passphrase-fd"
                                , "3"
                                ]
                        forM_ [theirs, ours] $ \vault -> do
                            run <-
                                cwtOn
                                    dir
                                    [ "address"
                                    , "--signing-key-vault"
                                    , vault
                                    , "--network-magic"
                                    , "42"
                                    , "--passphrase-fd"
                                    , "3"
                                    ]
                            runExit run `shouldBe` ExitSuccess
  where
    nubOrd = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

-- | The 32 secret bytes inside a vault, from stock age.
keyInside :: FilePath -> IO ByteString
keyInside vault = do
    plaintext <- plaintextOf vault
    case eitherDecodeStrict plaintext of
        Right (Object o)
            | Just (String hex) <- KeyMap.lookup "cborHex" o
            , Right bytes <- B16.decode (TE.encodeUtf8 hex) ->
                pure (BS.drop 2 bytes)
        other ->
            fail ("not a key envelope: " <> show (fromLeft "?" other))

-- | The plaintext of a vault made with the passphrase of the specs.
plaintextOf :: FilePath -> IO ByteString
plaintextOf vault = do
    bytes <- BS.readFile vault
    (code, plaintext, _) <- ageDecrypt secretText bytes
    code `shouldBe` ExitSuccess
    pure plaintext

-- | The first byte of the address, from its bech32 text.
addressHeader :: String -> Maybe Int
addressHeader text =
    case Bech32.decodeLenient (T.pack (takeWhile (/= '\n') text)) of
        Right (_, dataPart)
            | Just bytes <- Bech32.dataPartToBytes dataPart
            , not (BS.null bytes) ->
                Just (fromIntegral (BS.head bytes))
        _ -> Nothing
