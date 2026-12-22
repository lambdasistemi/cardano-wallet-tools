{- |
Module      : Cardano.Wallet.Tools.Wallet.NetworkGuardCommandsSpec
Description : bundle check and sign refuse a bundle whose addresses are of the other network
License     : Apache-2.0

The same bundles as the ledger spec, written to files and run through the
programs an operator runs. @bundle check@ refuses with its status and
writes the line of the check on standard error; @sign@ refuses with its
own status before it reads a passphrase or opens a vault, and writes no
witness. A passphrase descriptor that is not there is the observer of the
reading: a run that reads it says so, and a run that refused first does
not.
-}
module Cardano.Wallet.Tools.Wallet.NetworkGuardCommandsSpec (spec) where

import Cardano.Ledger.BaseTypes (Network (..))
import Cardano.Wallet.Tools.Ledger.Bundle (Bundle (..))
import Control.Monad (forM_)
import Data.List (isInfixOf, isSuffixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Word (Word32)
import Support.Ledger (fixedKey, strangerKey, thirdKey)
import Support.NetworkGuard
import Support.Offline (cwtOn, cwtWith, passphraseFile, secretText)
import Support.Wallet (Run (..), withoutNoRulesLine)
import System.Directory (listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

magics :: [Word32]
magics = testMagics <> [mainnetMagic']

checkOn :: FilePath -> [String] -> IO Run
checkOn dir extra = cwtOn dir (["bundle", "check", dir </> "bundle.json"] <> extra)

signOn :: SignerVariant -> FilePath -> IO Run
signOn variant dir =
    cwtOn dir (["sign", dir </> "bundle.json"] <> variantArgs variant dir)

witnessFiles :: FilePath -> IO [FilePath]
witnessFiles dir =
    filter (".witness" `isSuffixOf`) <$> listDirectory dir

summary :: Bundle -> String
summary bundle =
    "ok: transactions=1 signers="
        <> show (length (bundleSigners bundle))
        <> " networkMagic="
        <> show (bundleNetworkMagic bundle)

spec :: Spec
spec = describe "network guard" $ do
    describe "transaction address, through bundle check" $
        forM_ magics $ \magic ->
            it
                ( "magic "
                    <> show magic
                    <> ": refuses a version 1 output and a version 2 resolved input of the other network, status 22"
                )
                $ do
                    let other = otherNetwork (homeOf magic)
                        (one, tx) = versionOne magic [OutputAt 1]
                        (two, target, _, refs) = versionTwo magic [CollateralRef]
                        ref = case [r | (CollateralRef, r) <- refs] of
                            r : _ -> r
                            [] -> error "no collateral reference"
                    withBundleDir one $ \dir -> do
                        run <- checkOn dir []
                        runExit run `shouldBe` ExitFailure 22
                        runOut run `shouldBe` ""
                        runErr run
                            `shouldSatisfy` isInfixOf
                                ( transactionLine
                                    magic
                                    tx
                                    (placeAddress other (OutputAt 1))
                                    (outputRole 1)
                                    other
                                )
                    withBundleDir two $ \dir -> do
                        run <- checkOn dir []
                        runExit run `shouldBe` ExitFailure 22
                        runOut run `shouldBe` ""
                        runErr run
                            `shouldSatisfy` isInfixOf
                                ( transactionLine
                                    magic
                                    target
                                    (refAddress other)
                                    (refRole CollateralRef ref)
                                    other
                                )

    describe "signer address, through bundle check" $
        forM_ magics $ \magic ->
            it
                ( "magic "
                    <> show magic
                    <> ": refuses a signer of the other network by a line of its own, status 22"
                )
                $ do
                    let other = otherNetwork (homeOf magic)
                        home = homeOf magic
                        (bundle, tx) = versionOne magic [OutputAt 0]
                        wrongs = [signerOf fixedKey other, signerOf thirdKey other]
                        signers = signerOf strangerKey home :| wrongs
                    withBundleDir (withSigners signers bundle) $ \dir -> do
                        run <- checkOn dir []
                        runExit run `shouldBe` ExitFailure 22
                        forM_ wrongs $ \wrong ->
                            runErr run
                                `shouldSatisfy` isInfixOf (signerLine magic wrong other)
                        runErr run
                            `shouldSatisfy` isInfixOf
                                ( transactionLine
                                    magic
                                    tx
                                    (placeAddress other (OutputAt 0))
                                    (outputRole 0)
                                    other
                                )

    describe "consistent bundle, through bundle check and sign" $
        forM_ magics $ \magic ->
            it
                ( "magic "
                    <> show magic
                    <> ": passes bundle check as version 1 and as version 2, and sign goes on to open each key source it can"
                )
                $ do
                    let (one, _) = versionOne magic []
                        (two, _, _, _) = versionTwo magic []
                    forM_ [one, two] $ \bundle ->
                        withBundleDir bundle $ \dir -> do
                            run <- checkOn dir []
                            runExit run `shouldBe` ExitSuccess
                            lines (runOut run) `shouldBe` [summary bundle]
                            withoutNoRulesLine (runErr run) `shouldBe` ""
                    forM_ signerVariants $ \variant ->
                        withBundleDir one $ \dir -> do
                            run <- signOn variant dir
                            opened <- variantOpened variant dir run
                            (variantName variant, opened)
                                `shouldBe` (variantName variant, True)

    describe "sign refuses before the vault" $ do
        forM_ magics $ \magic -> forM_ signerVariants $ \variant ->
            it
                ( "magic "
                    <> show magic
                    <> ", "
                    <> variantName variant
                    <> ": a transaction or a signer of the other network, status 25, no key source opened, no witness"
                )
                $ do
                    let other = otherNetwork (homeOf magic)
                        (onTx, tx) = versionOne magic [WithdrawalAt]
                        (onSigner, _) = versionOne magic []
                        wrong = flippedSigner magic
                    withBundleDir onTx $ \dir -> do
                        run <- signOn variant dir
                        runExit run `shouldBe` ExitFailure 25
                        runOut run `shouldBe` ""
                        runErr run
                            `shouldSatisfy` isInfixOf
                                ( transactionLine
                                    magic
                                    tx
                                    (placeAddress other WithdrawalAt)
                                    (placeRole WithdrawalAt)
                                    other
                                )
                        variantOpened variant dir run `shouldReturn` False
                        witnessFiles dir `shouldReturn` []
                    withBundleDir (withSigners (wrong :| []) onSigner) $ \dir -> do
                        run <- signOn variant dir
                        runExit run `shouldBe` ExitFailure 25
                        runOut run `shouldBe` ""
                        runErr run
                            `shouldSatisfy` isInfixOf (signerLine magic wrong other)
                        variantOpened variant dir run `shouldReturn` False
                        witnessFiles dir `shouldReturn` []
        forM_ signerVariants $ \variant ->
            it
                ( "a version 2 resolved input of the other network, status 25, before any key source, "
                    <> variantName variant
                )
                $ do
                    let magic = 42
                        (bundle, target, _, refs) = versionTwo magic [SpendingRef]
                        ref = case [r | (SpendingRef, r) <- refs] of
                            r : _ -> r
                            [] -> error "no spending reference"
                    withBundleDir bundle $ \dir -> do
                        run <- signOn variant dir
                        runExit run `shouldBe` ExitFailure 25
                        runErr run
                            `shouldSatisfy` isInfixOf
                                ( transactionLine
                                    magic
                                    target
                                    (refAddress Mainnet)
                                    (refRole SpendingRef ref)
                                    Mainnet
                                )
                        variantOpened variant dir run `shouldReturn` False
                        witnessFiles dir `shouldReturn` []

    describe "bundle check --network-magic" $ do
        it
            "passes when the magic given is the declared one, from the flag, the variable and the configuration file"
            $ withBundleDir (fst (versionOne 42 []))
            $ \dir -> do
                let bundle = fst (versionOne 42 [])
                    file = dir </> "bundle.json"
                    config = dir </> "config.yaml"
                writeFile config "network-magic: 42\n"
                secret <- passphraseFile dir secretText
                byFlag <- checkOn dir ["--network-magic", "42"]
                byVariable <-
                    cwtWith
                        [("CWT_NETWORK_MAGIC", "42")]
                        secret
                        ["bundle", "check", file]
                byFile <-
                    cwtWith
                        []
                        secret
                        ["--wallet-config", config, "bundle", "check", file]
                forM_ [byFlag, byVariable, byFile] $ \run -> do
                    runExit run `shouldBe` ExitSuccess
                    lines (runOut run) `shouldBe` [summary bundle]
        it
            "refuses another magic with the words sign uses, status 22, from the flag, the variable and the configuration file"
            $ withBundleDir (fst (versionOne 42 []))
            $ \dir -> do
                let file = dir </> "bundle.json"
                    config = dir </> "config.yaml"
                    words' =
                        "the network magic is 7 and the bundle is built for network magic 42"
                writeFile config "network-magic: 7\n"
                secret <- passphraseFile dir secretText
                byFlag <- checkOn dir ["--network-magic", "7"]
                byVariable <-
                    cwtWith
                        [("CWT_NETWORK_MAGIC", "7")]
                        secret
                        ["bundle", "check", file]
                byFile <-
                    cwtWith
                        []
                        secret
                        ["--wallet-config", config, "bundle", "check", file]
                forM_ [byFlag, byVariable, byFile] $ \run -> do
                    runExit run `shouldBe` ExitFailure 22
                    runOut run `shouldBe` ""
                    runErr run `shouldSatisfy` isInfixOf words'
        it "refuses the other kind of magic, in both directions" $
            forM_ [(42, mainnetMagic'), (mainnetMagic', 42)] $ \(declared, given) ->
                withBundleDir (fst (versionOne declared [])) $ \dir -> do
                    run <- checkOn dir ["--network-magic", show given]
                    runExit run `shouldBe` ExitFailure 22
                    runErr run
                        `shouldSatisfy` isInfixOf
                            ( "the network magic is "
                                <> show given
                                <> " and the bundle is built for network magic "
                                <> show declared
                            )
        it
            "takes the magic and the signer's own overlay together: the overlay is joined and the magic is judged"
            $ withBundleDir (fst (versionOne 42 []))
            $ \dir -> do
                let together magic =
                        cwtOn
                            dir
                            [ "bundle"
                            , "check"
                            , "test/fixtures/bundle/example-bundle.json"
                            , "--rules"
                            , "test/fixtures/rules/packages/payment-minimum"
                            , "--local-overlay"
                            , "test/fixtures/rules/cardano-keri/other-steps/examples/payer.local-overlay.ttl"
                            , "--network-magic"
                            , magic
                            ]
                declared <- together "1"
                runExit declared `shouldBe` ExitSuccess
                runErr declared `shouldSatisfy` isInfixOf "local overlay: "
                other <- together "2"
                runExit other `shouldBe` ExitFailure 22
                runErr other `shouldSatisfy` isInfixOf "local overlay: "
                runErr other
                    `shouldSatisfy` isInfixOf
                        "the network magic is 2 and the bundle is built for network magic 1"
        it
            "still reports the checks of the bundle when the magic also differs"
            $ do
                let (bundle, tx) = versionOne 42 [OutputAt 1]
                withBundleDir bundle $ \dir -> do
                    run <- checkOn dir ["--network-magic", "7"]
                    runExit run `shouldBe` ExitFailure 22
                    runErr run
                        `shouldSatisfy` isInfixOf
                            ( transactionLine
                                42
                                tx
                                (placeAddress Mainnet (OutputAt 1))
                                (outputRole 1)
                                Mainnet
                            )
        it
            "reads a magic that is not a 32-bit number as a usage error, status 1, from the flag and the variable"
            $ withBundleDir (fst (versionOne 42 []))
            $ \dir -> do
                secret <- passphraseFile dir secretText
                -- the control: the same command line with a magic that is one
                control <- checkOn dir ["--network-magic", "42"]
                runExit control `shouldBe` ExitSuccess
                forM_ ["-1", "4294967296", "forty-two", "1.5"] $ \raw -> do
                    byFlag <- checkOn dir ["--network-magic", raw]
                    byVariable <-
                        cwtWith
                            [("CWT_NETWORK_MAGIC", raw)]
                            secret
                            ["bundle", "check", dir </> "bundle.json"]
                    forM_ [byFlag, byVariable] $ \run -> do
                        runExit run `shouldBe` ExitFailure 1
                        runOut run `shouldBe` ""
