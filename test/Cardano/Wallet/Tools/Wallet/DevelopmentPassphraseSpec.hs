{- |
Module      : Cardano.Wallet.Tools.Wallet.DevelopmentPassphraseSpec
Description : The passphrase variable exists on development networks only
License     : Apache-2.0

@CWT_PASSPHRASE@ is read on a development network and is refused by name
on mainnet, preprod and preview, and when it is set and empty. A
descriptor wins over it. A passphrase is never a flag or a key of the
configuration file. Every example runs the program as a process and
gives its passphrase on a descriptor or in the variable, never on a
terminal; the vault a refusal must not make is looked for on disk.
-}
module Cardano.Wallet.Tools.Wallet.DevelopmentPassphraseSpec (spec) where

import Cardano.Wallet.Tools.Wallet
    ( WalletCommand (..)
    , WalletMount (..)
    , defaultWalletMount
    , passphraseVariables
    )
import Cardano.Wallet.Tools.Wallet.Command.Create (runCreate)
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Data.List (isInfixOf)
import Data.Text qualified as T
import Support.Help (sectionOf)
import Support.Ledger (fixedKey, hexOf)
import Support.Offline
import Support.Vault (ageDecrypt, withEnv, withTempDir)
import Support.Wallet
import System.Directory (doesPathExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.DevelopmentPassphrase: the variable is for development networks"
        $ do
            it "creates a vault from the variable on a development network" $
                withTempDir "devpass" $ \dir -> do
                    let vault = dir </> "dev.age"
                    run <-
                        cwtWith
                            [("CWT_PASSPHRASE", "weak but fine")]
                            "/dev/null"
                            ["create", "--out", vault, "--network-magic", "42"]
                    runExit run `shouldBe` ExitSuccess
                    runErr run `shouldBe` ""
                    length (lines (runOut run)) `shouldBe` 1
                    bytes <- BS.readFile vault
                    (code, _, _) <- ageDecrypt "weak but fine" bytes
                    code `shouldBe` ExitSuccess

            forM_
                [ ("mainnet", 764824073 :: Int)
                , ("preprod", 1)
                , ("preview", 2)
                ]
                $ \(name, magic') ->
                    describe ("on " <> name <> " (network magic " <> show magic' <> ")") $ do
                        it "create refuses the variable by name and makes no vault" $
                            withTempDir "devpass" $ \dir -> do
                                let vault = dir </> "p.age"
                                run <-
                                    cwtWith
                                        [("CWT_PASSPHRASE", "weak")]
                                        "/dev/null"
                                        ["create", "--out", vault, "--network-magic", show magic']
                                runExit run `shouldBe` ExitFailure 23
                                runOut run `shouldBe` ""
                                runErr run `shouldSatisfy` isInfixOf "CWT_PASSPHRASE"
                                runErr run `shouldSatisfy` isInfixOf name
                                runErr run `shouldSatisfy` isInfixOf (show magic')
                                runErr run `shouldSatisfy` (not . isInfixOf "weak")
                                doesPathExist vault `shouldReturn` False
                        it "address refuses the variable by name, before reading the vault" $
                            withTempDir "devpass" $ \dir -> do
                                run <-
                                    cwtWith
                                        [("CWT_PASSPHRASE", "weak")]
                                        "/dev/null"
                                        [ "address"
                                        , "--signing-key-vault"
                                        , dir </> "no-such-vault.age"
                                        , "--network-magic"
                                        , show magic'
                                        ]
                                runExit run `shouldBe` ExitFailure 24
                                runOut run `shouldBe` ""
                                runErr run `shouldSatisfy` isInfixOf "CWT_PASSPHRASE"
                                runErr run `shouldSatisfy` isInfixOf name
                        it
                            "the descriptor wins over the variable, which is then not consulted"
                            $ withTempDir "devpass"
                            $ \dir -> do
                                let vault = dir </> "d.age"
                                secret <- passphraseFile dir "right one"
                                run <-
                                    cwtWith
                                        [("CWT_PASSPHRASE", "wrong one")]
                                        secret
                                        [ "create"
                                        , "--out"
                                        , vault
                                        , "--network-magic"
                                        , show magic'
                                        , "--passphrase-fd"
                                        , "3"
                                        ]
                                runExit run `shouldBe` ExitSuccess
                                bytes <- BS.readFile vault
                                (right, _, _) <- ageDecrypt "right one" bytes
                                (wrong, _, _) <- ageDecrypt "wrong one" bytes
                                (right, wrong)
                                    `shouldBe` (ExitSuccess, ExitFailure 1)

            it "refuses the variable when it is set and empty" $
                withTempDir "devpass" $ \dir -> do
                    let vault = dir </> "e.age"
                    run <-
                        cwtWith
                            [("CWT_PASSPHRASE", "")]
                            "/dev/null"
                            ["create", "--out", vault, "--network-magic", "42"]
                    runExit run `shouldBe` ExitFailure 23
                    runOut run `shouldBe` ""
                    runErr run `shouldSatisfy` isInfixOf "CWT_PASSPHRASE"
                    runErr run `shouldSatisfy` isInfixOf "empty"
                    doesPathExist vault `shouldReturn` False

            it
                "is not a flag: a passphrase on the command line is a command line that cannot be read"
                $ withTempDir "devpass"
                $ \dir -> do
                    let vault = dir </> "f.age"
                    run <-
                        cwtWith
                            []
                            "/dev/null"
                            [ "create"
                            , "--out"
                            , vault
                            , "--network-magic"
                            , "42"
                            , "--passphrase"
                            , "hunter2"
                            ]
                    runExit run `shouldBe` ExitFailure 1
                    runErr run `shouldSatisfy` isInfixOf "--passphrase"
                    doesPathExist vault `shouldReturn` False

            describe
                "is not a key of the configuration file, for any command that reads one"
                $ forM_ configCases
                $ \(label, prepare) ->
                    it label $
                        withTempDir "devpass" $ \dir -> do
                            (args, status, made) <- prepare dir
                            let config = dir </> "config.yaml"
                            -- a key of every spelling a passphrase could be given in; the
                            -- descriptor named in the file is not open either
                            writeFile
                                config
                                "passphrase: from the file\npassphrase-fd: 3\nnetwork-magic: 42\n"
                            -- no descriptor, no variable, and no terminal: the only
                            -- thing left to read a passphrase from is the file
                            run <- invokeDetached Cwt [] (["--wallet-config", config] <> args)
                            runExit run `shouldBe` ExitFailure status
                            runOut run `shouldBe` ""
                            runErr run
                                `shouldSatisfy` isInfixOf "cannot read a passphrase from the terminal"
                            forM_ made $ \path ->
                                doesPathExist path `shouldReturn` False

            it
                "is named on the page of each command that asks for a passphrase, the variable in the documentation"
                $ forM_ [["create"], ["address"], ["sign"]]
                $ \path -> do
                    run <- viaCwt (path <> ["--help"]) ""
                    runExit run `shouldBe` ExitSuccess
                    runOut run `shouldSatisfy` isInfixOf "--passphrase-fd"
                    docs <- readFile "docs/wallet.md"
                    sectionOf "cwt" path (lines docs)
                        `shouldSatisfy` any (isInfixOf "CWT_PASSPHRASE")
            variableNaming

{- | The commands that ask for a passphrase: what each is run with, the
status of its refusal and what it must not leave behind.
-}
configCases
    :: [ ( String
         , FilePath -> IO ([String], Int, [FilePath])
         )
       ]
configCases =
    [
        ( "create"
        , \dir ->
            pure
                (
                    [ "create"
                    , "--out"
                    , dir </> "c.age"
                    , "--network-magic"
                    , "42"
                    ]
                , 23
                , [dir </> "c.age"]
                )
        )
    ,
        ( "address"
        , \dir -> do
            writeVaultOf (dir </> "a.age") fixedKey
            pure
                (
                    [ "address"
                    , "--signing-key-vault"
                    , dir </> "a.age"
                    , "--network-magic"
                    , "42"
                    ]
                , 24
                , []
                )
        )
    ,
        ( "sign"
        , \dir -> do
            bundle <- singularBundle
            BS.writeFile (dir </> "bundle.json") bundle
            txs <- bundleTransactions' bundle
            singularKey >>= writeVaultFrom (dir </> "s.age") secretText
            pure
                (
                    [ "sign"
                    , dir </> "bundle.json"
                    , "--signing-key-vault"
                    , dir </> "s.age"
                    ]
                , 25
                , [ dir </> hexOf (btxIdentity t) <> ".witness"
                  | t <- txs
                  ]
                )
        )
    ,
        ( "seal"
        , \dir ->
            pure
                (
                    [ "seal"
                    , "--signing-key"
                    , "test/fixtures/vault/golden/payment.skey"
                    , "--out"
                    , dir </> "s2.age"
                    ]
                , 20
                , [dir </> "s2.age"]
                )
        )
    ,
        ( "sign-tx"
        , \_ ->
            pure
                (
                    [ "sign-tx"
                    , "--signing-key-vault"
                    , "test/fixtures/vault/golden/cli.vault.age"
                    ]
                , 21
                , []
                )
        )
    ]

-- | The refusal names the variable the program read, whatever its prefix.
variableNaming :: Spec
variableNaming =
    describe "the refusal names the variable that was read" $ do
        let mount = defaultWalletMount{mountEnvOverride = Just "HOST_"}
            refusalOf environment = withEnv environment $
                withTempDir "devpass" $ \dir -> do
                    parsed <-
                        parseWalletOn
                            mount
                            environment
                            [ "create"
                            , "--out"
                            , dir </> "v.age"
                            , "--network-magic"
                            , "1"
                            ]
                    case parsed of
                        Right (Create options) ->
                            runCreate (passphraseVariables mount) options
                        other -> fail ("not a create: " <> show other)
        it "names the host's variable when only it is set" $ do
            Left message <- refusalOf [("HOST_PASSPHRASE", "weak")]
            T.unpack message `shouldSatisfy` isInfixOf "HOST_PASSPHRASE"
            T.unpack message `shouldSatisfy` (not . isInfixOf "CWT_PASSPHRASE")
        it "names the canonical variable when only it is set" $ do
            Left message <- refusalOf [("CWT_PASSPHRASE", "weak")]
            T.unpack message `shouldSatisfy` isInfixOf "CWT_PASSPHRASE"
            T.unpack message `shouldSatisfy` (not . isInfixOf "HOST_PASSPHRASE")
        it
            "names the host's variable when both are set, the one the program reads first"
            $ do
                Left message <-
                    refusalOf [("HOST_PASSPHRASE", "weak"), ("CWT_PASSPHRASE", "weaker")]
                T.unpack message `shouldSatisfy` isInfixOf "HOST_PASSPHRASE"
