{- |
Module      : Cardano.Wallet.Tools.Wallet.NetworkGuardSubmitSpec
Description : submit sends nothing of a bundle whose addresses are of the other network
License     : Apache-2.0

The bundle, the settings and the provider all name the same magic in
every row, so that the only disagreement is the one between the declared
magic and an address. A bundle that disagrees is refused before anything
is sent, with the status of a refused submit; the provider question stays
as it was, a provider that serves another network and a provider that
cannot say being two different answers.
-}
module Cardano.Wallet.Tools.Wallet.NetworkGuardSubmitSpec (spec) where

import Cardano.Wallet.Tools.Ledger.Bundle (Bundle (..), encodeBundle)
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Data.List (isInfixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Word (Word32)
import Support.Chain
import Support.Ledger (ConwayTx, fixedKey)
import Support.NetworkGuard
import Support.Vault (withTempDir)
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

magics :: [Word32]
magics = [42, mainnetMagic']

{- | A scenario of the bundle: its transactions signed by the fixed key, a
chain that holds what they spend, serves the magic given and accepts at
once.
-}
withBundleScenario
    :: Word32
    -> Served
    -> Bundle
    -> [ConwayTx]
    -> (Scenario -> IO a)
    -> IO a
withBundleScenario _ served bundle txs action = withTempDir "guard-submit" $ \dir -> do
    let witnessDir = dir </> "witnesses"
        file = dir </> "bundle.json"
        bytes = encodeBundle bundle
    BS.writeFile file bytes
    createDirectoryIfMissing True witnessDir
    writeWitnessFiles witnessDir [witnessFor fixedKey tx | tx <- txs]
    fake <-
        newFake
            setup
                { fsOutputs = fundedOutputs fixedKey txs
                , fsServed = served
                , fsPlans = replicate (length txs) (Accept 0)
                }
    action
        Scenario
            { scDir = dir
            , scTxs = txs
            , scBundle = file
            , scBundleBytes = bytes
            , scWitnessDir = witnessDir
            , scFake = fake
            }

-- | The settings given as the network magic the command is told.
runAs :: Word32 -> Scenario -> IO (ExitCode, String, String)
runAs settings s =
    runSubmitArgs (scFake s) $
        takeWhile (/= "--network-magic") (submitArgs s)
            <> ["--network-magic", show settings]

spec :: Spec
spec = describe "network guard" $ do
    describe "submit, a bundle of one network" $
        forM_ magics $ \magic -> do
            it
                ( "magic "
                    <> show magic
                    <> ": sends a consistent bundle (the control)"
                )
                $ do
                    let (bundle, tx) = versionOne magic []
                    withBundleScenario magic (Serves (fromIntegral magic)) bundle [tx] $ \s -> do
                        (code, _, err) <- runAs magic s
                        (code, err) `shouldBe` (ExitSuccess, err)
                        sentIds (scFake s) `shouldReturn` idsOf [tx]
            it
                ( "magic "
                    <> show magic
                    <> ": refuses an output of the other network, sends nothing, says which"
                )
                $ do
                    let other = otherNetwork (homeOf magic)
                        (bundle, tx) = versionOne magic [OutputAt 1]
                    withBundleScenario magic (Serves (fromIntegral magic)) bundle [tx] $ \s -> do
                        (code, _, err) <- runAs magic s
                        code `shouldBe` ExitFailure 10
                        err
                            `shouldSatisfy` isInfixOf
                                ( transactionLine
                                    magic
                                    tx
                                    (placeAddress other (OutputAt 1))
                                    (outputRole 1)
                                    other
                                )
                        sentIds (scFake s) `shouldReturn` []
                        fakeEvents (scFake s) `shouldReturn` []
            it
                ( "magic "
                    <> show magic
                    <> ": refuses a signer of the other network by the shared check, sends nothing"
                )
                $ do
                    let other = otherNetwork (homeOf magic)
                        (bundle, tx) = versionOne magic []
                        wrong = flippedSigner magic
                    withBundleScenario
                        magic
                        (Serves (fromIntegral magic))
                        (withSigners (wrong :| []) bundle)
                        [tx]
                        $ \s -> do
                            (code, _, err) <- runAs magic s
                            code `shouldBe` ExitFailure 10
                            err `shouldSatisfy` isInfixOf (signerLine magic wrong other)
                            sentIds (scFake s) `shouldReturn` []
                            fakeEvents (scFake s) `shouldReturn` []

    describe "submit, the provider question stays" $ do
        it
            "a provider that serves another network is refused, naming the three networks"
            $ do
                let (bundle, tx) = versionOne 42 []
                withBundleScenario 42 (Serves 44) bundle [tx] $ \s -> do
                    (code, _, err) <- runAs 42 s
                    code `shouldBe` ExitFailure 10
                    forM_
                        [ "the bundle is for network 42"
                        , "the settings select network 42"
                        , "the provider's network is 44"
                        ]
                        $ \fragment -> err `shouldSatisfy` isInfixOf fragment
                    sentIds (scFake s) `shouldReturn` []
                    fakeEvents (scFake s) >>= (`shouldSatisfy` (not . null))
        it
            "a provider that cannot say what network it serves is another answer, with its own status"
            $ do
                let (bundle, tx) = versionOne 42 []
                withBundleScenario 42 ServedUnavailable bundle [tx] $ \s -> do
                    (code, _, err) <- runAs 42 s
                    code `shouldBe` ExitFailure 12
                    err `shouldSatisfy` isInfixOf "the provider's network is unknown"
                    sentIds (scFake s) `shouldReturn` []
        it
            "a bundle that is both of the other network and on a provider that serves another one is refused before the provider is asked"
            $ do
                let (bundle, tx) = versionOne 42 [OutputAt 0]
                withBundleScenario 42 (Serves 44) bundle [tx] $ \s -> do
                    (code, _, err) <- runAs 42 s
                    code `shouldBe` ExitFailure 10
                    err `shouldSatisfy` isInfixOf "transaction-network:"
                    err `shouldSatisfy` (not . isInfixOf "the provider's network is")
                    sentIds (scFake s) `shouldReturn` []
                    fakeEvents (scFake s) `shouldReturn` []
