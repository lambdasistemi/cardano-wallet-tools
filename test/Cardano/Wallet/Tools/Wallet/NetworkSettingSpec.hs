{- |
Module      : Cardano.Wallet.Tools.Wallet.NetworkSettingSpec
Description : One network setting, read from a flag, a variable and the file
License     : Apache-2.0

The network magic is one setting of the shared group. @create@ and
@address@ require it and print the address for the magic given; a host
command that reads the shared settings gets it unchanged.
-}
module Cardano.Wallet.Tools.Wallet.NetworkSettingSpec (spec) where

import Control.Monad (forM_)
import Data.List (isInfixOf)
import Support.Offline
import Support.Vault (withTempDir)
import Support.Wallet
import System.Directory (doesPathExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.NetworkSetting: the network magic, one setting"
        $ do
            it
                "is accepted from the flag, the variable and the wallet configuration file alike"
                $ withTempDir "network"
                $ \dir -> do
                    secret <- passphraseFile dir secretText
                    let config = dir </> "config.yaml"
                    writeFile config "network-magic: 42\n"
                    viaFlag <-
                        cwtWith
                            []
                            secret
                            [ "create"
                            , "--out"
                            , dir </> "a.age"
                            , "--network-magic"
                            , "42"
                            , "--passphrase-fd"
                            , "3"
                            ]
                    viaVariable <-
                        cwtWith
                            [("CWT_NETWORK_MAGIC", "42")]
                            secret
                            ["create", "--out", dir </> "b.age", "--passphrase-fd", "3"]
                    viaFile <-
                        cwtWith
                            []
                            secret
                            [ "--wallet-config"
                            , config
                            , "create"
                            , "--out"
                            , dir </> "c.age"
                            , "--passphrase-fd"
                            , "3"
                            ]
                    map runExit [viaFlag, viaVariable, viaFile]
                        `shouldBe` replicate 3 ExitSuccess
                    -- three keys, three addresses of the same network
                    forM_ [viaFlag, viaVariable, viaFile] $ \run ->
                        take 10 (runOut run) `shouldBe` "addr_test1"

            it
                "is required by create and by address, naming the flag, the variable and the key"
                $ forM_
                    [["create", "--out", "v.age"], ["address", "--signing-key", "k"]]
                $ \args -> do
                    run <- cwtWith [] "/dev/null" args
                    runExit run `shouldBe` ExitFailure 1
                    runOut run `shouldBe` ""
                    forM_ ["--network-magic", "CWT_NETWORK_MAGIC", "network-magic"] $ \name ->
                        runErr run `shouldSatisfy` isInfixOf name

            it
                "refuses a magic that is not a 32-bit number, whichever source it comes from"
                $ withTempDir "network"
                $ \dir -> do
                    secret <- passphraseFile dir secretText
                    -- the control: the same command line with a magic that is one
                    control <-
                        cwtWith
                            []
                            secret
                            [ "create"
                            , "--out"
                            , dir </> "control.age"
                            , "--network-magic"
                            , "42"
                            , "--passphrase-fd"
                            , "3"
                            ]
                    runExit control `shouldBe` ExitSuccess
                    forM_ ["-1", "4294967296", "forty-two", "1.5"] $ \raw -> do
                        viaFlag <-
                            cwtWith
                                []
                                secret
                                [ "create"
                                , "--out"
                                , dir </> "v.age"
                                , "--network-magic"
                                , raw
                                , "--passphrase-fd"
                                , "3"
                                ]
                        viaVariable <-
                            cwtWith
                                [("CWT_NETWORK_MAGIC", raw)]
                                secret
                                ["create", "--out", dir </> "w.age", "--passphrase-fd", "3"]
                        map runExit [viaFlag, viaVariable]
                            `shouldBe` replicate 2 (ExitFailure 1)
                        doesPathExist (dir </> "v.age") `shouldReturn` False
                        doesPathExist (dir </> "w.age") `shouldReturn` False

            it "accepts the largest magic" $
                withTempDir "network" $ \dir -> do
                    secret <- passphraseFile dir secretText
                    run <-
                        cwtWith
                            []
                            secret
                            [ "create"
                            , "--out"
                            , dir </> "m.age"
                            , "--network-magic"
                            , "4294967295"
                            , "--passphrase-fd"
                            , "3"
                            ]
                    runExit run `shouldBe` ExitSuccess

            it
                "reaches a command of a host that reads the shared settings, as it reaches the tree"
                $ do
                    host <- invokeEnv Host [("CWT_NETWORK_MAGIC", "42")] ["network"] ""
                    runExit host `shouldBe` ExitSuccess
                    runErr host `shouldBe` ""
                    runOut host `shouldBe` "42\n"
                    byFlag <- invoke Host ["network", "--network-magic", "7"] ""
                    runOut byFlag `shouldBe` "7\n"
