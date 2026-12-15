{- |
Module      : Cardano.Wallet.Tools.Wallet.SendBundleSpec
Description : send writes a bundle for a key that is held elsewhere
License     : Apache-2.0

A person whose key is somewhere else gets a bundle v1 from @send@ and
completes it with @sign@ and @submit@, on another machine. @--bundle
FILE@ takes the place of the signer: it names the wallet by @--from
ADDRESS@, whose key hash is the bundle's signer, and no vault is opened.
The bundle's effects are the lines of the summary; the file is created
exclusively, and only after the summary was shown and the person
agreed.
-}
module Cardano.Wallet.Tools.Wallet.SendBundleSpec (spec) where

import Cardano.Ledger.Api.Tx (bodyTxL)
import Cardano.Ledger.Api.Tx.Out (addrTxOutL)
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , BundleTransaction (..)
    , bundleRefusals
    , bundleVersion
    , decodeBundle
    )
import Cardano.Wallet.Tools.Ledger.Envelope
    ( decodeTransactionEnvelope
    )
import Cardano.Wallet.Tools.Ledger.Payment (paymentSummary)
import Data.ByteString qualified as BS
import Data.Foldable (toList)
import Data.List (isInfixOf)
import Data.Text qualified as T
import Lens.Micro ((^.))
import Support.Ledger (hexOf, scriptOutput)
import Support.Payment (payee, renderAddress, walletAddress)
import Support.Send
import Support.Terminal
import Support.Wallet (parseWallet)
import System.Directory (doesPathExist, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SendBundle: a bundle for a key held elsewhere"
        $ do
            writesTheBundle
            completedBySignAndSubmit
            namesTheWalletAndNothingElse
            leavesNothingBehindUnlessConfirmed

wallet :: String
wallet = T.unpack (renderAddress walletAddress)

wanted :: [Ask]
wanted = [ask payee 100000 [((0, 0), 2)]]

recipient :: String
recipient = concatMap recipientText wanted

bundleLine :: World -> FilePath -> [String]
bundleLine _ file =
    ["send"]
        <> concat [["--to", recipientText a] | a <- wanted]
        <> ["--bundle", file, "--from", wallet]
        <> providerArguments

writesTheBundle :: Spec
writesTheBundle =
    describe "the bundle" $ do
        it
            "is a bundle v1 of the payment, signed by the wallet's address, with the summary as its effects"
            $ withWorld defaultHoldings id
            $ \world -> do
                let file = worldDirectory world </> "send.bundle.json"
                -- the signer settings are in the environment and are not read
                (code, out, err) <-
                    runTreeWith
                        world
                        [("CWT_SIGNING_KEY_VAULT", "/no/such/vault.age")]
                        (bundleLine world file <> ["--yes"])
                (code, err) `shouldBe` (ExitSuccess, err)
                bytes <- BS.readFile file
                bundle <- either (fail . show) pure (decodeBundle bytes)
                bundleVersion `shouldBe` 1
                bundleCommand bundle `shouldBe` "send"
                bundleNetworkMagic bundle `shouldBe` 42
                toList (bundleSigners bundle) `shouldBe` [T.pack wallet]
                bundleRefusals bundle `shouldBe` []
                expectedPay <-
                    either
                        (fail . show)
                        pure
                        (expectedPayment (worldHoldings world) wanted)
                [transaction] <- pure (toList (bundleTransactions bundle))
                tx <-
                    either
                        (fail . show)
                        pure
                        (decodeTransactionEnvelope (bundleTxEnvelope transaction))
                expected <- expectedBody (worldHoldings world) wanted
                tx ^. bodyTxL `shouldBe` expected
                bundleTxEffects transaction `shouldBe` paymentSummary expectedPay
                lines out `shouldBe` [hexOf (bundleTxIdentity transaction)]
                submissions world `shouldReturn` []
                addressReads world `shouldReturn` [walletBytes]
        it "is checked by bundle check" $
            withWorld defaultHoldings id $ \world -> do
                let file = worldDirectory world </> "send.bundle.json"
                _ <- runTree world (bundleLine world file <> ["--yes"])
                (code, _, err) <- runTree world ["bundle", "check", file]
                (code, err) `shouldBe` (ExitSuccess, err)
        it
            "shows the summary on standard error before it is written, and says where"
            $ withWorld defaultHoldings id
            $ \world -> do
                let file = worldDirectory world </> "send.bundle.json"
                (_, _, err) <- runTree world (bundleLine world file <> ["--yes"])
                expectedPay <-
                    either
                        (fail . show)
                        pure
                        (expectedPayment (worldHoldings world) wanted)
                map T.unpack (paymentSummary expectedPay)
                    `shouldSatisfy` all (`isInfixOf` err)
                err `shouldSatisfy` isInfixOf file
        it "is never written over a file that is there" $
            withWorld defaultHoldings id $ \world -> do
                let file = worldDirectory world </> "send.bundle.json"
                BS.writeFile file "a file that was here"
                (code, out, err) <- runTree world (bundleLine world file <> ["--yes"])
                code `shouldBe` ExitFailure 27
                out `shouldBe` ""
                err `shouldSatisfy` isInfixOf file
                BS.readFile file `shouldReturn` "a file that was here"

completedBySignAndSubmit :: Spec
completedBySignAndSubmit =
    describe "completed elsewhere"
        $ it
            "sign writes the witness and submit puts the same transaction on the chain"
        $ withWorld defaultHoldings id
        $ \world -> do
            let file = worldDirectory world </> "send.bundle.json"
                witnesses = worldDirectory world </> "witnesses"
            (_, out, _) <- runTree world (bundleLine world file <> ["--yes"])
            (signed, _, signErr) <-
                runTree
                    world
                    [ "sign"
                    , file
                    , "--signing-key"
                    , worldKeyFile world
                    , "--out"
                    , witnesses
                    ]
            (signed, signErr) `shouldBe` (ExitSuccess, signErr)
            (submitted, _, submitErr) <-
                runTree
                    world
                    ( [ "submit"
                      , file
                      , "--witnesses"
                      , witnesses
                      ]
                        <> providerArguments
                    )
            (submitted, submitErr) `shouldBe` (ExitSuccess, submitErr)
            expected <- expectedBody (worldHoldings world) wanted
            sentTransactions world `shouldReturn` [expected]
            ids <- submissions world
            map hexOf ids `shouldBe` lines out

namesTheWalletAndNothingElse :: Spec
namesTheWalletAndNothingElse =
    describe "the command line" $ do
        it "reads --bundle with --from" $
            withWorld defaultHoldings id $ \world ->
                parseWallet (bundleLine world "b.json")
                    >>= (`shouldSatisfy` either (const False) (const True))
        it "does not read --bundle without --from" $
            parseWallet
                ( ["send", "--to", recipient]
                    <> ["--bundle", "b.json"]
                    <> providerArguments
                )
                >>= (`shouldSatisfy` either (isInfixOf "--from" . show) (const False))
        it
            "does not read --from without --bundle: the vault has its own address"
            $ parseWallet
                ( ["send", "--to", recipient]
                    <> ["--from", wallet, "--signing-key", "k.skey"]
                    <> providerArguments
                )
                >>= (`shouldSatisfy` either (isInfixOf "--from" . show) (const False))
        it
            "refuses a wallet address of another network than the settings', naming it"
            $ withWorld defaultHoldings id
            $ \world -> do
                let file = worldDirectory world </> "send.bundle.json"
                (code, out, err) <-
                    runTree
                        world
                        ( ["send", "--to", recipient]
                            <> ["--bundle", file, "--from", mainnetAddress]
                            <> providerArguments
                            <> ["--yes"]
                        )
                code `shouldBe` ExitFailure 27
                out `shouldBe` ""
                err `shouldSatisfy` isInfixOf mainnetAddress
                doesPathExist file `shouldReturn` False
        it "refuses a wallet address of a script, which no key can sign for" $
            withWorld defaultHoldings id $ \world -> do
                let file = worldDirectory world </> "send.bundle.json"
                    script =
                        T.unpack
                            ( renderAddress
                                (scriptOutput 7 ^. addrTxOutL)
                            )
                (code, out, err) <-
                    runTree
                        world
                        ( ["send", "--to", recipient]
                            <> ["--bundle", file, "--from", script]
                            <> providerArguments
                            <> ["--yes"]
                        )
                code `shouldBe` ExitFailure 27
                out `shouldBe` ""
                err `shouldSatisfy` isInfixOf script
                doesPathExist file `shouldReturn` False

leavesNothingBehindUnlessConfirmed :: Spec
leavesNothingBehindUnlessConfirmed =
    describe "without a confirmation" $ do
        it "a no on the terminal writes no bundle" $
            withWorld defaultHoldings id $ \world -> do
                let file = worldDirectory world </> "send.bundle.json"
                outcome <-
                    onTerminal
                        [("[y/N]", "n\n")]
                        (runTreeTerminal world [] (bundleLine world file))
                let ((code, out), _) = outcomeResult outcome
                code `shouldBe` ExitFailure 27
                out `shouldBe` ""
                expectedPay <-
                    either
                        (fail . show)
                        pure
                        (expectedPayment (worldHoldings world) wanted)
                inOrder
                    (outcomeTerminal outcome)
                    (map T.unpack (paymentSummary expectedPay) <> ["[y/N]", "declined"])
                -- nothing it says, to the person, speaks of signing: nothing is signed
                outcomeTerminal outcome `shouldSatisfy` isInfixOf "Write the bundle"
                outcomeTerminal outcome `shouldSatisfy` (not . isInfixOf "sign")
                doesPathExist file `shouldReturn` False
        it
            "a disk that fills while the bundle is written leaves no file, and a retry then writes it"
            $ withWorld defaultHoldings id
            $ \world -> do
                let file = worldDirectory world </> "send.bundle.json"
                listed <- listDirectory (worldDirectory world)
                (code, out, err) <-
                    runTreeLimited world (bundleLine world file <> ["--yes"])
                code `shouldBe` ExitFailure 27
                out `shouldBe` ""
                err `shouldSatisfy` isInfixOf file
                doesPathExist file `shouldReturn` False
                -- nothing is left beside it either
                listDirectory (worldDirectory world) >>= (`shouldMatchList` listed)
                (retried, _, retriedErr) <-
                    runTree world (bundleLine world file <> ["--yes"])
                (retried, retriedErr) `shouldBe` (ExitSuccess, retriedErr)
                doesPathExist file `shouldReturn` True
        it "no terminal and no --yes writes no bundle" $
            withWorld defaultHoldings id $ \world -> do
                let file = worldDirectory world </> "send.bundle.json"
                ((code, _, err), _) <-
                    withoutTerminal (runTreeSeen world [] (bundleLine world file))
                code `shouldBe` ExitFailure 27
                err `shouldSatisfy` isInfixOf "--yes"
                doesPathExist file `shouldReturn` False
