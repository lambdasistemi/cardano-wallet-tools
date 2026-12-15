{- |
Module      : Cardano.Wallet.Tools.Wallet.SubmitBoundarySpec
Description : The edges of submit: addresses of another network, a deadline that holds whatever is blocked, paths that cannot be used
License     : Apache-2.0

Ways a run could end in the wrong place. A signer address of another
network than the one agreed is refused before anything is sent. The
deadline of a confirmation ends the run with its own status whichever
read is blocked, and not as an uncertain answer. A witness directory that
cannot be read, and a receipt file that cannot be created, are refused
before anything is sent and not found out afterwards. A transaction the
chain already holds is told as held even when the run stopped before
reaching it.
-}
module Cardano.Wallet.Tools.Wallet.SubmitBoundarySpec (spec) where

import Cardano.Crypto.DSIGN (Ed25519DSIGN, SignKeyDSIGN)
import Cardano.Ledger.Address (Addr (..), serialiseAddr)
import Cardano.Ledger.BaseTypes (Network (Mainnet))
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , encodeBundle
    )
import Cardano.Wallet.Tools.Wallet
    ( Entry (..)
    , How (..)
    , Outcome (..)
    , Receipt (..)
    , SubmitTerms (..)
    , submitBundle
    )
import Codec.Binary.Bech32 qualified as Bech32
import Data.Aeson (Value (String))
import Data.ByteString qualified as BS
import Data.List (isInfixOf)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Data.Text qualified as T
import Support.Chain
import Support.Ledger
import System.Directory (createDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)
import System.Posix.User (getEffectiveUserID)
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SubmitBoundary: the edges of submit"
        $ do
            it
                "refuses a signer address of another network than the one agreed, before anything is sent"
                $ withScenario
                $ \s -> do
                    let bundle = bundleOf (scTxs s)
                        stranger = mainnetText fixedKey
                    BS.writeFile
                        (scBundle s)
                        ( encodeBundle
                            bundle{bundleSigners = fixedSigner :| [stranger]}
                        )
                    (code, _, err) <- runSubmit s
                    code `shouldBe` ExitFailure 10
                    err `shouldSatisfy` isInfixOf (T.unpack stranger)
                    err `shouldSatisfy` isInfixOf "network"
                    sentIds (scFake s) `shouldReturn` []
            it
                "a deadline that passes while a read is blocked ends the run as a timeout, not as an uncertain answer"
                $ withScenarioOf
                    [10000, 10000, 10000]
                    (\f -> f{fsInclusionFault = Just InclusionBlocksAfterSend})
                $ \s -> do
                    fakeSetPlans (scFake s) [Accept 0]
                    (code, out, _) <-
                        runSubmitArgs
                            (scFake s)
                            (submitArgs s <> ["--confirm-timeout", "1"])
                    code `shouldBe` ExitFailure 13
                    sentIds (scFake s) `shouldReturn` take 1 (idsOf (scTxs s))
                    receipt <- receiptOf out
                    map snd (outcomesOf receipt)
                        `shouldBe` ["sent-unknown", "not-sent", "not-sent"]
            it
                "a witness directory that cannot be read is refused naming it, before anything is sent"
                $ do
                    root <- (== 0) <$> getEffectiveUserID
                    if root
                        then pendingWith "a superuser reads any directory"
                        else withScenario $ \s -> do
                            let closed = scDir s </> "closed"
                            createDirectory closed
                            setFileMode closed 0o000
                            (code, _, err) <-
                                runSubmitArgs
                                    (scFake s)
                                    (replace (scWitnessDir s) closed (submitArgs s))
                            setFileMode closed 0o700
                            code `shouldBe` ExitFailure 10
                            err `shouldSatisfy` isInfixOf closed
                            sentIds (scFake s) `shouldReturn` []
            it
                "a receipt file that cannot be created is refused naming it, before anything is sent"
                $ withScenario
                $ \s -> do
                    let path = scDir s </> "no-such-directory" </> "receipt.json"
                    (code, _, err) <-
                        runSubmitArgs
                            (scFake s)
                            (submitArgs s <> ["--receipt", path])
                    code `shouldBe` ExitFailure 10
                    err `shouldSatisfy` isInfixOf path
                    sentIds (scFake s) `shouldReturn` []
            it
                "submitBundle takes the backend, the bytes of the bundle and the witnesses, and says what it did"
                $ withScenario
                $ \s -> do
                    fakeSetPlans (scFake s) (replicate 3 (Accept 0))
                    done <-
                        submitBundle
                            (fakeBackend (scFake s))
                            (SubmitTerms 42 5)
                            (scBundleBytes s)
                            [witnessOver fixedKey tx | tx <- scTxs s]
                    (receipt, code) <- either (fail . show) pure done
                    code `shouldBe` ExitSuccess
                    receiptBundleHash receipt
                        `shouldBe` blake2b256 (scBundleBytes s)
                    map entryIdentity (receiptEntries receipt)
                        `shouldBe` idsOf (scTxs s)
                    [how | Entry _ (Confirmed how _) _ <- receiptEntries receipt]
                        `shouldBe` replicate 3 Sent
                    sentIds (scFake s) `shouldReturn` idsOf (scTxs s)
            it
                "submitBundle refuses bytes that are not a bundle, and sends nothing"
                $ withScenario
                $ \s -> do
                    done <-
                        submitBundle
                            (fakeBackend (scFake s))
                            (SubmitTerms 42 5)
                            (BS.drop 3 (scBundleBytes s))
                            [witnessOver fixedKey tx | tx <- scTxs s]
                    either (const True) (const False) done `shouldBe` True
                    sentIds (scFake s) `shouldReturn` []
            it
                "a receipt copy that cannot be completed after successful sends ends with status 26, the full receipt on standard output and the file named"
                $ withScenario
                $ \s -> do
                    fakeSetPlans (scFake s) (replicate 3 (Accept 0))
                    let path = scDir s </> "receipt.json"
                    (code, out, err) <-
                        runSubmitWith
                            withNoFileWrites
                            (scFake s)
                            (submitArgs s <> ["--receipt", path])
                    code `shouldBe` ExitFailure 26
                    sentIds (scFake s) `shouldReturn` idsOf (scTxs s)
                    receipt <- receiptOf out
                    map snd (outcomesOf receipt) `shouldBe` replicate 3 "confirmed"
                    err `shouldSatisfy` isInfixOf path
            it
                "a receipt copy that cannot be completed does not hide a run that did not succeed"
                $ withScenario
                $ \s -> do
                    fakeSetPlans (scFake s) [Accept 0, Unknown "no answer" False]
                    let path = scDir s </> "receipt.json"
                    (code, _, err) <-
                        runSubmitWith
                            withNoFileWrites
                            (scFake s)
                            (submitArgs s <> ["--receipt", path])
                    code `shouldBe` ExitFailure 15
                    err `shouldSatisfy` isInfixOf path
            it
                "a transaction the chain holds is told as held although the run stopped before it"
                $ withScenarioOf
                    [10000, 10000, 10000]
                    id
                $ \s -> do
                    let ids = idsOf (scTxs s)
                    held <-
                        newFake
                            setup
                                { fsOutputs = fundedOutputs fixedKey (scTxs s)
                                , fsHeld = [ids !! 2]
                                , fsPlans = [Unknown "no answer" False]
                                }
                    (code, out, _) <- runSubmitArgs held (submitArgs s)
                    code `shouldBe` ExitFailure 15
                    receipt <- receiptOf out
                    map snd (outcomesOf receipt)
                        `shouldBe` ["sent-unknown", "not-sent", "confirmed"]
                    transactionField (idText (scTxs s !! 2)) "how" receipt
                        `shouldBe` Just (String "found")
  where
    replace from to = map (\w -> if w == from then to else w)

-- | An address of the fixed key's credential, on the main network.
mainnetText :: SignKeyDSIGN Ed25519DSIGN -> Text
mainnetText key =
    case addressOf key of
        Addr _ credential stake ->
            either
                (error . ("bech32: " <>) . show)
                id
                ( Bech32.encode
                    (either (error . show) id (Bech32.humanReadablePartFromText "addr"))
                    ( Bech32.dataPartFromBytes
                        (serialiseAddr (Addr Mainnet credential stake))
                    )
                )
        other -> error ("not a key address: " <> show other)
