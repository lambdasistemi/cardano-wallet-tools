{- |
Module      : Cardano.Wallet.Tools.Wallet.CorpusSpec
Description : The commands cwt had keep their behaviour under their new names
License     : Apache-2.0

@vault seal@ is @seal@ and @sign@ is @sign-tx@; what they write is what
they wrote. A signed transaction is the committed one byte for byte, a
vault opens with stock @age@ to the key payload and is private to its
owner, and a vault already there is left as it was.
-}
module Cardano.Wallet.Tools.Wallet.CorpusSpec (spec) where

import Cardano.Wallet.Tools.Vault.File
    ( VaultRefusal (..)
    , renderVaultRefusal
    )
import Cardano.Wallet.Tools.Vault.Payload
    ( encodeV1Payload
    , parseSigningKeyEnvelope
    )
import Data.Bits ((.&.))
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.List (isPrefixOf)
import Data.Text qualified as T
import Support.Vault
import Support.Wallet
import System.Directory (doesPathExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (fileMode, getFileStatus)
import Test.Hspec

spec :: Spec
spec = describe
    "Cardano.Wallet.Tools.Wallet.Corpus: cwt command lines under their frozen names"
    $ do
        it
            "sign-tx with a plaintext key writes the committed signed transaction"
            $ do
                unsigned <- readFile "test/fixtures/vault/golden/unsigned.cbor.hex"
                expected <- readHexFixture "golden/signed.expected.cbor.hex"
                run <-
                    viaCwt
                        ["sign-tx", "--signing-key", fixturePath "golden/payment.skey"]
                        unsigned
                runExit run `shouldBe` ExitSuccess
                runErr run
                    `shouldBe` ( "cwt: signing with key file "
                                    <> fixturePath "golden/payment.skey"
                                    <> "\n"
                               )
                runOut run `shouldBe` BC.unpack (B16.encode expected)

        it
            "seal, then sign-tx with the vault, writes the same signed transaction"
            $ withTempDir "corpus"
            $ \dir -> do
                let vault = dir </> "payment.age"
                    secret = dir </> "passphrase"
                BS.writeFile secret "corpus passphrase\n"
                unsigned <- readFile "test/fixtures/vault/golden/unsigned.cbor.hex"
                expected <- readHexFixture "golden/signed.expected.cbor.hex"
                sealed <-
                    invokeWith
                        Cwt
                        secret
                        [ "seal"
                        , "--signing-key"
                        , fixturePath "golden/payment.skey"
                        , "--out"
                        , vault
                        , "--passphrase-fd"
                        , "3"
                        , "--work-factor"
                        , "10"
                        ]
                        ""
                sealed `shouldBe` Run ExitSuccess "" ""
                signed <-
                    invokeWith
                        Cwt
                        secret
                        [ "sign-tx"
                        , "--signing-key-vault"
                        , vault
                        , "--passphrase-fd"
                        , "3"
                        ]
                        unsigned
                runExit signed `shouldBe` ExitSuccess
                runOut signed `shouldBe` BC.unpack (B16.encode expected)
                runErr signed
                    `shouldBe` ("cwt: signing with vault " <> vault <> ", no identity\n")

        it
            "seal writes a vault that stock age opens to the key payload, mode 0600"
            $ withTempDir "corpus"
            $ \dir -> do
                let vault = dir </> "payment.age"
                    secret = dir </> "passphrase"
                BS.writeFile secret "corpus passphrase\n"
                keyFile <- readFixture "golden/payment.skey"
                payload <- case parseSigningKeyEnvelope keyFile of
                    Right key -> pure (encodeV1Payload key)
                    Left refusal -> fail (show refusal)
                run <-
                    invokeWith
                        Cwt
                        secret
                        [ "seal"
                        , "--signing-key"
                        , fixturePath "golden/payment.skey"
                        , "--out"
                        , vault
                        , "--passphrase-fd"
                        , "3"
                        , "--work-factor"
                        , "10"
                        ]
                        ""
                runExit run `shouldBe` ExitSuccess
                written <- BS.readFile vault
                (code, plaintext, _) <- ageDecrypt "corpus passphrase" written
                code `shouldBe` ExitSuccess
                plaintext `shouldBe` payload
                mode <- fileMode <$> getFileStatus vault
                (mode .&. 0o777) `shouldBe` 0o600

        it
            "seal onto an existing path refuses, names it, and leaves it as it was"
            $ withTempDir "corpus"
            $ \dir -> do
                let vault = dir </> "payment.age"
                    secret = dir </> "passphrase"
                BS.writeFile secret "corpus passphrase\n"
                BS.writeFile vault "an existing wallet"
                run <-
                    invokeWith
                        Cwt
                        secret
                        [ "seal"
                        , "--signing-key"
                        , fixturePath "golden/payment.skey"
                        , "--out"
                        , vault
                        , "--passphrase-fd"
                        , "3"
                        , "--work-factor"
                        , "10"
                        ]
                        ""
                runExit run `shouldBe` ExitFailure 20
                runOut run `shouldBe` ""
                runErr run
                    `shouldBe` ( "cwt: "
                                    <> T.unpack (renderVaultRefusal (VaultPathExists vault))
                                    <> "\n"
                               )
                BS.readFile vault `shouldReturn` "an existing wallet"

        it "seal of what is not a key refuses before creating the vault" $
            withTempDir "corpus" $ \dir -> do
                let vault = dir </> "payment.age"
                    secret = dir </> "passphrase"
                BS.writeFile secret "corpus passphrase\n"
                run <-
                    invokeWith
                        Cwt
                        secret
                        [ "seal"
                        , "--signing-key"
                        , fixturePath "payment.vkey"
                        , "--out"
                        , vault
                        , "--passphrase-fd"
                        , "3"
                        ]
                        ""
                runExit run `shouldBe` ExitFailure 20
                runOut run `shouldBe` ""
                runErr run
                    `shouldBe` ( "cwt: seal input is not a signing key: "
                                    <> fixturePath "payment.vkey"
                                    <> "\n"
                               )
                doesPathExist vault `shouldReturn` False

        it "sign-tx refuses what it cannot sign with the status of sign-tx" $ do
            missing <-
                viaCwt ["sign-tx", "--signing-key", "no-such-key.skey"] ""
            runExit missing `shouldBe` ExitFailure 21
            runOut missing `shouldBe` ""
            runErr missing
                `shouldBe` "cwt: cannot read the signing key file: no-such-key.skey\n"
            notHex <-
                viaCwt
                    ["sign-tx", "--signing-key", fixturePath "golden/payment.skey"]
                    "not hex\n"
            runExit notHex `shouldBe` ExitFailure 21
            runOut notHex `shouldBe` ""
            lines (runErr notHex)
                `shouldSatisfy` \case
                    [signer, refusal] ->
                        "cwt: signing with key file " `isPrefixOf` signer
                            && "cwt: invalid CBOR hex: " `isPrefixOf` refusal
                    _ -> False

        it "bundle check refuses with the status of bundle check" $ do
            missing <- viaCwt ["bundle", "check", "no-such-bundle.json"] ""
            runExit missing `shouldBe` ExitFailure 22
