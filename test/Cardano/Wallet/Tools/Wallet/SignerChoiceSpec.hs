{- |
Module      : Cardano.Wallet.Tools.Wallet.SignerChoiceSpec
Description : An explicit signer wins, and sign-tx says which signer it used
License     : Apache-2.0

A signer given on the command line overrides a vault or a key that comes
from the environment or from the wallet configuration file, whichever of
the two it is and whichever it overrides: nothing is refused, the choice
that was made wins. A command that signs says on standard error which
signer it used.
-}
module Cardano.Wallet.Tools.Wallet.SignerChoiceSpec (spec) where

import Cardano.Wallet.Tools.Cli.Vault (SigningKeySource (..))
import Cardano.Wallet.Tools.Vault.Passphrase (PassphraseSource (..))
import Cardano.Wallet.Tools.Wallet
    ( WalletCommand (..)
    , defaultWalletMount
    )
import Cardano.Wallet.Tools.Wallet.Command.SignTx (SignTxOptions (..))
import Control.Monad (forM, forM_)
import Data.ByteString qualified as BS
import Data.List (isInfixOf, nub)
import Data.Text qualified as T
import Support.Vault
    ( encryptAtFactor
    , identityLabelsOfPayload
    , readFixture
    , withTempDir
    )
import Support.Wallet
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SignerChoice: which signer signs"
        $ do
            describe "an explicit key file" $ do
                it "wins over a vault of the environment" $
                    signer
                        [("CWT_SIGNING_KEY_VAULT", "env.age")]
                        []
                        ["--signing-key", "flag.skey"]
                        `shouldReturn` Just (PlaintextKey "flag.skey")
                it "wins over a vault of the wallet configuration file" $
                    withConfig "signing-key-vault: file.age\n" $ \file ->
                        signer [] ["--wallet-config", file] ["--signing-key", "flag.skey"]
                            `shouldReturn` Just (PlaintextKey "flag.skey")
            describe "an explicit vault" $ do
                it "wins over a vault of the environment" $
                    signer
                        [("CWT_SIGNING_KEY_VAULT", "env.age")]
                        []
                        ["--signing-key-vault", "flag.age"]
                        `shouldReturn` Just (VaultKey "flag.age" PassphraseTerminal Nothing)
                it "wins over a vault of the wallet configuration file" $
                    withConfig "signing-key-vault: file.age\n" $ \file ->
                        signer
                            []
                            ["--wallet-config", file]
                            ["--signing-key-vault", "flag.age"]
                            `shouldReturn` Just (VaultKey "flag.age" PassphraseTerminal Nothing)
                it "wins over a key file of the environment and of the file" $ do
                    signer
                        [("CWT_SIGNING_KEY", "env.skey")]
                        []
                        ["--signing-key-vault", "flag.age"]
                        `shouldReturn` Just (VaultKey "flag.age" PassphraseTerminal Nothing)
                    withConfig "signing-key: file.skey\n" $ \file ->
                        signer
                            []
                            ["--wallet-config", file]
                            ["--signing-key-vault", "flag.age"]
                            `shouldReturn` Just (VaultKey "flag.age" PassphraseTerminal Nothing)
            describe "without an explicit signer" $
                it "a vault comes before a key file, as the profile has them" $
                    signer
                        [ ("CWT_SIGNING_KEY_VAULT", "env.age")
                        , ("CWT_SIGNING_KEY", "env.skey")
                        ]
                        []
                        []
                        `shouldReturn` Just (VaultKey "env.age" PassphraseTerminal Nothing)
            describe "the signer is stated" $ do
                it "a key file, by its path, on the first line of standard error" $ do
                    run <- viaCwt ["sign-tx", "--signing-key", golden "payment.skey"] "zz"
                    take 1 (lines (runErr run))
                        `shouldBe` ["cwt: signing with key file " <> golden "payment.skey"]
                it "a vault of one identity and no selector, by the identity it holds" $ do
                    run <-
                        invokeWith
                            Cwt
                            (golden "passphrase")
                            [ "sign-tx"
                            , "--signing-key-vault"
                            , golden "cli.vault.age"
                            , "--passphrase-fd"
                            , "3"
                            ]
                            "zz"
                    take 1 (lines (runErr run))
                        `shouldBe` [ "cwt: signing with vault "
                                        <> golden "cli.vault.age"
                                        <> ", identity core_development"
                                   ]
                it
                    "a vault of several identities, by the identity as well, so that two identities differ"
                    $ do
                        labels <-
                            readFixture "tx-sign/payload.json" >>= identityLabelsOfPayload
                        length labels `shouldSatisfy` (> 1)
                        lineOfLabel <- forM labels $ \label -> do
                            run <-
                                invokeWith
                                    Cwt
                                    (txSign "passphrase")
                                    [ "sign-tx"
                                    , "--signing-key-vault"
                                    , txSign "vault.age"
                                    , "--passphrase-fd"
                                    , "3"
                                    , "--vault-identity"
                                    , T.unpack label
                                    ]
                                    "zz"
                            pure (T.unpack label, take 1 (lines (runErr run)))
                        forM_ lineOfLabel $ \(label, line) ->
                            line
                                `shouldBe` [ "cwt: signing with vault "
                                                <> txSign "vault.age"
                                                <> ", identity "
                                                <> label
                                           ]
                        nub (map snd lineOfLabel)
                            `shouldSatisfy` ((== length labels) . length)
                it "a plain vault without an identity says it has none" $
                    withPlainVault $ \vault secret -> do
                        run <- viaVault vault secret [] []
                        take 1 (lines (runErr run))
                            `shouldBe` ["cwt: signing with vault " <> vault <> ", no identity"]
                it
                    "a plain vault that is given an identity is refused, from the flag, the variable and the file"
                    $ withPlainVault
                    $ \vault secret -> withConfig "vault-identity: alice\n" $ \file -> do
                        viaFlag <- viaVault vault secret [] ["--vault-identity", "alice"]
                        viaVariable <-
                            viaVault vault secret [("CWT_VAULT_IDENTITY", "alice")] []
                        viaFile <- viaVault vault secret [] ["--wallet-config", file]
                        forM_ [viaFlag, viaVariable, viaFile] $ \run -> do
                            runExit run `shouldBe` ExitFailure 21
                            runOut run `shouldBe` ""
                            runErr run `shouldSatisfy` isInfixOf "`alice`"
                            runErr run `shouldSatisfy` (not . isInfixOf "signing with")
                it
                    "a vault whose plaintext is not a key is refused as any other, with an identity from the flag, the variable and the file"
                    $ do
                        vkeyFixture <- readFixture "payment.vkey"
                        forM_
                            ( [("a verification key", vkeyFixture), ("an empty array", "[]")]
                                :: [(String, BS.ByteString)]
                            )
                            $ \(_what, plaintext) ->
                                withVaultOf plaintext $ \vault secret ->
                                    withConfig "vault-identity: alice\n" $ \file -> do
                                        viaFlag <-
                                            viaVault vault secret [] ["--vault-identity", "alice"]
                                        viaVariable <-
                                            viaVault vault secret [("CWT_VAULT_IDENTITY", "alice")] []
                                        viaFile <- viaVault vault secret [] ["--wallet-config", file]
                                        withoutIdentity <- viaVault vault secret [] []
                                        runExit withoutIdentity `shouldBe` ExitFailure 21
                                        forM_ [viaFlag, viaVariable, viaFile] $ \run -> do
                                            runExit run `shouldBe` ExitFailure 21
                                            runOut run `shouldBe` ""
                                            runErr run `shouldBe` runErr withoutIdentity
                                            runErr run `shouldSatisfy` (not . isInfixOf "signing with")
                                            runErr run `shouldSatisfy` (not . isInfixOf "alice")
                it
                    "a vault of several identities names the identity it took, whichever source named it"
                    $ do
                        run <-
                            invokeFull
                                Cwt
                                [("CWT_VAULT_IDENTITY", "bob")]
                                (txSign "passphrase")
                                [ "sign-tx"
                                , "--signing-key-vault"
                                , txSign "vault.age"
                                , "--passphrase-fd"
                                , "3"
                                ]
                                "zz"
                        take 1 (lines (runErr run))
                            `shouldBe` ["cwt: signing with vault " <> txSign "vault.age" <> ", identity bob"]
                it "no signer is stated when none could be loaded" $ do
                    run <- viaCwt ["sign-tx", "--signing-key", "no-such.skey"] ""
                    runErr run
                        `shouldBe` "cwt: cannot read the signing key file: no-such.skey\n"
  where
    golden name = "test/fixtures/vault/golden/" <> name
    txSign name = "test/fixtures/vault/tx-sign/" <> name
    signer environment beforeCommand afterCommand =
        either
            (const Nothing)
            (\case SignTx s -> Just (signTxKey s); _ -> Nothing)
            <$> parseWalletOn
                defaultWalletMount
                environment
                (["sign-tx"] <> beforeCommand <> afterCommand)
    -- a vault of the v1 format: the key and no identity, opened with "pass"
    withPlainVault action = do
        key <- readFixture "golden/payment.skey"
        withVaultOf key action
    -- a vault of the v1 format around any plaintext, opened with "pass"
    withVaultOf plaintext action =
        withTempDir "plain" $ \dir -> do
            bytes <- encryptAtFactor 10 "pass" plaintext
            BS.writeFile (dir </> "vault.age") bytes
            writeFile (dir </> "passphrase") "pass\n"
            action (dir </> "vault.age") (dir </> "passphrase")
    viaVault vault secret environment extra =
        invokeFull
            Cwt
            environment
            secret
            ( (if "--wallet-config" `elem` extra then take 2 extra else [])
                <> ["sign-tx", "--signing-key-vault", vault, "--passphrase-fd", "3"]
                <> (if "--wallet-config" `elem` extra then drop 2 extra else extra)
            )
            "zz"
    withConfig contents action =
        withTempDir "signer" $ \dir -> do
            let file = dir </> "config.yaml"
            writeFile file contents
            action file
