{- |
Module      : Cardano.Wallet.Tools.Wallet.SubmitBytesSpec
Description : What is submitted is the bundle's body with the witnesses attached
License     : Apache-2.0

The bytes handed to the chain are the transaction of the bundle with its
witnesses attached and nothing else changed: the body bytes are the ones
the bundle's envelope carries, an indefinite-length body included, so its
hash is the identity the bundle records and the signatures made over that
identity stay valid. The expected bytes are cut from the envelope by
position and hashed by an independent library.
-}
module Cardano.Wallet.Tools.Wallet.SubmitBytesSpec (spec) where

import Cardano.Crypto.DSIGN (rawDeserialiseSignKeyDSIGN)
import Cardano.Wallet.Tools.Ledger.Witness (assembleWitnessed)
import Cardano.Wallet.Tools.Wallet (ChainBackend (..))
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Lockness.Seam.Objects (TxId (..))
import Lockness.Submit
    ( SignedTransaction (..)
    , SubmitResult (..)
    , Submitter (..)
    )
import Support.Chain
import Support.Ledger
import Support.Offline
import Support.Vault (withTempDir)
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SubmitBytes: the bytes as signed"
        $ do
            fakeRows
            it
                "the transactions submitted carry the bundle's body bytes and the witnesses given, chained fixed-length bodies"
                $ withScenario
                $ \s -> do
                    fakeSetPlans (scFake s) (replicate 3 (Accept 0))
                    (code, _, _) <- runSubmit s
                    code `shouldBe` ExitSuccess
                    sent <- fakeSent (scFake s)
                    length sent `shouldBe` 3
                    forM_ (zip sent (scTxs s)) $ \(bytes, tx) -> do
                        sameBody bytes (envelopeBytes tx)
                        blake2b256 (bodySlice bytes) `shouldBe` identityOf tx
                        witnessesIn (txFromCbor bytes)
                            `shouldBe` [witnessOver fixedKey tx]
            it
                "the Singular bundle's indefinite-length body is submitted as it was signed"
                $ withTempDir "bytes"
                $ \dir -> do
                    txs <- singularBundle >>= bundleTransactions'
                    secret <- singularSecret
                    key <-
                        maybe (fail "key") pure (rawDeserialiseSignKeyDSIGN secret)
                    let bundlePath = dir </> "bundle.json"
                        witnessDir = dir </> "witnesses"
                        ledgerTxs = map btxTx txs
                    createDirectoryIfMissing True witnessDir
                    singularBundle >>= BS.writeFile bundlePath
                    writeWitnessFiles witnessDir [witnessFor key tx | tx <- ledgerTxs]
                    fake <-
                        newFake
                            setup
                                { fsOutputs = fundedOutputs key ledgerTxs
                                , fsSigners = [verKeyBytes key]
                                , fsPlans = replicate (length txs) (Accept 0)
                                }
                    (code, _, err) <-
                        runSubmitArgs
                            fake
                            [ "submit"
                            , bundlePath
                            , "--witnesses"
                            , witnessDir
                            , "--koios-url"
                            , koiosUrl
                            , "--network-magic"
                            , "42"
                            ]
                    -- standard error holds the witness files used and nothing else
                    (code, err)
                        `shouldBe` ( ExitSuccess
                                   , unlines
                                        [ "cwt: witness file: "
                                            <> (witnessDir </> fst (witnessFor key t))
                                        | t <- ledgerTxs
                                        ]
                                   )
                    sent <- fakeSent fake
                    length sent `shouldBe` length txs
                    forM_ (zip sent txs) $ \(bytes, t) -> do
                        sameBody bytes (btxCbor t)
                        blake2b256 (bodySlice bytes) `shouldBe` btxIdentity t
                        -- the witness set is the one given, and verifies over the body hash
                        witnessesIn (txFromCbor bytes)
                            `shouldBe` [witnessOver key (btxTx t)]
                        all
                            (witnessVerifies (txFromCbor bytes))
                            (witnessesIn (txFromCbor bytes))
                            `shouldBe` True
                    sentIds fake `shouldReturn` map btxIdentity txs
                    -- the instrument can fail: the body of another transaction is another slice
                    bodySlice (btxCbor (last txs))
                        `shouldNotBe` bodySlice (btxCbor (headOf txs))
  where
    sameBody sent original = bodySlice sent `shouldBe` bodySlice original
    envelopeBytes = txBytes

-- | The fake chain judges what it is sent: the instrument of the rows above.
fakeRows :: Spec
fakeRows =
    describe "the fake chain checks the witnesses it is sent" $ do
        it "refuses a transaction without the witness of a required key" $
            withScenario $ \s -> do
                let tx = head' (scTxs s)
                answer <-
                    submitTx
                        (chainSubmitter (fakeBackend (scFake s)))
                        (SignedTransaction (txBytes tx))
                answer `shouldSatisfy` isRejected
        it "refuses a transaction signed by another key" $
            withScenario $ \s -> do
                let tx = head' (scTxs s)
                    signed = assembleWitnessed tx [witnessOver strangerKey tx]
                answer <-
                    submitTx
                        (chainSubmitter (fakeBackend (scFake s)))
                        (SignedTransaction (txBytes signed))
                answer `shouldSatisfy` isRejected
        it "refuses a witness whose signature is over something else" $
            withScenario $ \s -> do
                let tx = head' (scTxs s)
                    signed =
                        assembleWitnessed
                            tx
                            [witnessOverMessage fixedKey "not the identity"]
                answer <-
                    submitTx
                        (chainSubmitter (fakeBackend (scFake s)))
                        (SignedTransaction (txBytes signed))
                answer `shouldSatisfy` isRejected
        it "takes a transaction with the witness of the required key" $
            withScenario $ \s -> do
                fakeSetPlans (scFake s) [Accept 0]
                let tx = head' (scTxs s)
                    signed = assembleWitnessed tx [witnessOver fixedKey tx]
                answer <-
                    submitTx
                        (chainSubmitter (fakeBackend (scFake s)))
                        (SignedTransaction (txBytes signed))
                answer `shouldBe` Submitted (TxId (identityOf tx))
  where
    head' = headOf
    isRejected = \case
        Rejected _ -> True
        _ -> False
