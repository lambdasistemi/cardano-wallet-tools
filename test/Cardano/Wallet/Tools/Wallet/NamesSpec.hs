{- |
Module      : Cardano.Wallet.Tools.Wallet.NamesSpec
Description : The names of the settings are one set, in every program
License     : Apache-2.0

The flags, the variables (@CWT_*@) and the keys of the one wallet
configuration file are the same in every program that contains the
tree. A host may add variables of its own in front of the canonical
ones; the order is the flag, the host's variable, the canonical
variable, the file, and the default.
-}
module Cardano.Wallet.Tools.Wallet.NamesSpec (spec) where

import Cardano.Wallet.Tools.Cli.Vault (SigningKeySource (..))
import Cardano.Wallet.Tools.Wallet
    ( WalletCommand (..)
    , WalletMount (..)
    , defaultWalletMount
    )
import Cardano.Wallet.Tools.Wallet.Command.SignTx (SignTxOptions (..))
import Data.List (isInfixOf)
import Support.Vault (withTempDir)
import Support.Wallet
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.Names: the names of the settings"
        $ do
            describe "canonical variables" $ do
                it "CWT_SIGNING_KEY names the signing key" $
                    signTx defaultWalletMount [("CWT_SIGNING_KEY", "env.skey")] []
                        `shouldReturn` key "env.skey"
                it "the flag comes before the variable" $
                    signTx
                        defaultWalletMount
                        [("CWT_SIGNING_KEY", "env.skey")]
                        ["--signing-key", "flag.skey"]
                        `shouldReturn` key "flag.skey"
                it "no other prefix is read" $
                    signTx defaultWalletMount [("WALLET_SIGNING_KEY", "env.skey")] []
                        `shouldReturn` Nothing

            describe "the wallet configuration file" $ do
                it "is named by --wallet-config" $
                    withConfig "signing-key: file.skey\n" $ \file ->
                        signTx defaultWalletMount [] ["--wallet-config", file]
                            `shouldReturn` key "file.skey"
                it "is named by CWT_CONFIG_FILE, the flag first" $
                    withConfig "signing-key: file.skey\n" $ \file ->
                        withConfig "signing-key: other.skey\n" $ \other -> do
                            signTx defaultWalletMount [("CWT_CONFIG_FILE", file)] []
                                `shouldReturn` key "file.skey"
                            signTx
                                defaultWalletMount
                                [("CWT_CONFIG_FILE", file)]
                                ["--wallet-config", other]
                                `shouldReturn` key "other.skey"
                it "comes after the variable" $
                    withConfig "signing-key: file.skey\n" $ \file ->
                        signTx
                            defaultWalletMount
                            [("CWT_SIGNING_KEY", "env.skey")]
                            ["--wallet-config", file]
                            `shouldReturn` key "env.skey"
                it "is under XDG_CONFIG_HOME/cwt when none is named" $
                    withTempDir "xdg" $ \dir -> do
                        createDirectoryIfMissing True (dir </> "cwt")
                        writeFile (dir </> "cwt" </> "config.yaml") "signing-key: xdg.skey\n"
                        signTx defaultWalletMount [("XDG_CONFIG_HOME", dir)] []
                            `shouldReturn` key "xdg.skey"

            describe "a configuration file that was asked for" $ do
                it "is refused, naming the file, when it does not exist" $
                    withTempDir "config" $ \dir -> do
                        let missing = dir <> "/none.yaml"
                        refusalNaming missing
                            =<< parseWalletOn
                                defaultWalletMount
                                []
                                ["--wallet-config", missing, "sign-tx", "--signing-key", "k"]
                        refusalNaming missing
                            =<< parseWalletOn
                                defaultWalletMount
                                [("CWT_CONFIG_FILE", missing)]
                                ["sign-tx", "--signing-key", "k"]
                it "does not fall back to the variables when it is refused" $
                    withTempDir "config" $ \dir ->
                        signTx
                            defaultWalletMount
                            [("CWT_SIGNING_KEY", "env.skey")]
                            ["--wallet-config", dir <> "/none.yaml"]
                            `shouldReturn` Nothing
                it "may be the default file, absent" $
                    withTempDir "xdg" $ \dir ->
                        signTx
                            defaultWalletMount
                            [("XDG_CONFIG_HOME", dir), ("CWT_SIGNING_KEY", "env.skey")]
                            []
                            `shouldReturn` key "env.skey"

            describe "a host's own variables" $ do
                let mount = defaultWalletMount{mountEnvOverride = Just "HOST_"}
                it "are read before the canonical ones" $
                    signTx
                        mount
                        [ ("HOST_SIGNING_KEY", "host.skey")
                        , ("CWT_SIGNING_KEY", "env.skey")
                        ]
                        []
                        `shouldReturn` key "host.skey"
                it "leave the canonical ones working" $
                    signTx mount [("CWT_SIGNING_KEY", "env.skey")] []
                        `shouldReturn` key "env.skey"
                it "name the configuration file as well" $
                    withConfig "signing-key: file.skey\n" $ \file ->
                        signTx mount [("HOST_CONFIG_FILE", file)] []
                            `shouldReturn` key "file.skey"
                it "are not read by a program without them" $
                    signTx defaultWalletMount [("HOST_SIGNING_KEY", "host.skey")] []
                        `shouldReturn` Nothing
  where
    key path = Just (SignTx (SignTxOptions (PlaintextKey path) Nothing False))
    signTx mount environment args =
        either (const Nothing) Just
            <$> parseWalletOn mount environment ("sign-tx" : args)
    withConfig contents action =
        withTempDir "config" $ \dir -> do
            let file = dir </> "config.yaml"
            writeFile file contents
            action file
    refusalNaming file = \case
        Left errors ->
            show errors `shouldSatisfy` isInfixOf file
        Right command ->
            expectationFailure ("read a command: " <> show command)
