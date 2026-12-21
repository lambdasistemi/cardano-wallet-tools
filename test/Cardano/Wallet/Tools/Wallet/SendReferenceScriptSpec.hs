{- |
Module      : Cardano.Wallet.Tools.Wallet.SendReferenceScriptSpec
Description : send never selects an output that carries a reference script or a datum
License     : Apache-2.0

A wallet's address can hold outputs that are not money: a deployed
reference script that other transactions read, or an output that carries
a datum. Spending one destroys what it carries. These specs state what
@send@ must do about it, through the real command against the fake chain
of the test suite, so that only the selection of the command is under
test: a payment the plain output covers is paid from the plain output
only, and a payment only a carrier could cover is refused with status 27,
with nothing signed, sent or written.

Each spec names the outputs by what they are. The record of a run is the
inputs of the transaction the chain was given, or the refusal and its
message.
-}
module Cardano.Wallet.Tools.Wallet.SendReferenceScriptSpec (spec) where

import Cardano.Crypto.DSIGN (deriveVerKeyDSIGN)
import Cardano.Ledger.Api.Scripts.Data
    ( Data (..)
    , Datum (..)
    , dataToBinaryData
    , hashData
    )
import Cardano.Ledger.Api.Tx.Body (inputsTxBodyL, outputsTxBodyL)
import Cardano.Ledger.Api.Tx.Out
    ( TxOut
    , addrTxOutL
    , datumTxOutL
    , referenceScriptTxOutL
    , valueTxOutL
    )
import Cardano.Ledger.BaseTypes (StrictMaybe (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (Script, fromNativeScript)
import Cardano.Ledger.Keys (VKey (..), coerceKeyRole, hashKey)
import Cardano.Ledger.Mary.Value (MaryValue (..), MultiAsset (..))
import Cardano.Ledger.Shelley.Scripts (mkRequireSignature)
import Cardano.Ledger.TxIn (TxIn)
import Data.Foldable (toList)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Lens.Micro ((&), (.~), (^.))
import PlutusCore.Data qualified as PLC
import Support.Chain (FakeSetup (..))
import Support.Ledger (fixedKey)
import Support.Payment
    ( maryValue
    , outputAt
    , payee
    , renderAddress
    , walletAddress
    , walletOutput
    )
import Support.Send
import System.Directory (doesPathExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SendReferenceScript: outputs that carry a script or a datum are not spent"
        $ do
            mapM_
                ( \carrier ->
                    describe ("an output carrying " <> carrierName carrier) $ do
                        paidFromThePlainOutput carrier
                        refusedWhenOnlyTheCarrierCovers carrier
                )
                [ReferenceScript, InlineDatum, HashedDatum]
            controls

-- | What a large output of the wallet carries besides its value.
data Carrier
    = ReferenceScript
    | InlineDatum
    | HashedDatum
    | Tokens

carrierName :: Carrier -> String
carrierName = \case
    ReferenceScript -> "a reference script"
    InlineDatum -> "an inline datum"
    HashedDatum -> "a datum hash"
    Tokens -> "tokens"

scriptCarried :: Script ConwayEra
scriptCarried =
    fromNativeScript
        ( mkRequireSignature
            (coerceKeyRole (hashKey (VKey (deriveVerKeyDSIGN fixedKey))))
        )

-- | The large output: a hundred ada and what the carrier adds.
largeOutput :: Maybe Carrier -> TxOut ConwayEra
largeOutput = \case
    Nothing -> walletOutput hundred
    Just ReferenceScript ->
        walletOutput hundred & referenceScriptTxOutL .~ SJust scriptCarried
    Just InlineDatum ->
        walletOutput hundred & datumTxOutL .~ Datum (dataToBinaryData datum)
    Just HashedDatum ->
        walletOutput hundred & datumTxOutL .~ DatumHash (hashData datum)
    Just Tokens -> walletOutput (maryValue 100000000 [((0, 0), 10)])
  where
    hundred = maryValue 100000000 []
    datum = Data (PLC.I 42) :: Data ConwayEra

-- | The small output: ten ada and nothing else.
smallOutput :: TxOut ConwayEra
smallOutput = walletOutput (maryValue 10000000 [])

{- | A wallet of two outputs: the large one, then the small plain one,
the first and the second of a fixed transaction.
-}
withHeld :: Maybe Carrier -> (World -> IO a) -> IO a
withHeld carrier =
    withWorld [] $ \s ->
        s
            { fsAddressOutputs =
                [
                    ( walletBytes
                    ,
                        [ (outputAt 0, largeOutput carrier)
                        , (outputAt 1, smallOutput)
                        ]
                    )
                ]
            }

-- | What an input of the wallet is, by its reference.
labelOf :: Maybe Carrier -> TxIn -> String
labelOf carrier ref
    | ref == outputAt 0 =
        maybe
            "large plain output"
            (("large output with " <>) . carrierName)
            carrier
    | ref == outputAt 1 = "small plain output"
    | otherwise = "an output nobody put there: " <> show ref

-- | The inputs of each transaction the chain was given, by what they are.
selectedBy :: Maybe Carrier -> World -> IO [[String]]
selectedBy carrier world = do
    bodies <- sentTransactions world
    pure
        [ map (labelOf carrier) (Set.toList (body ^. inputsTxBodyL))
        | body <- bodies
        ]

-- | The wallet's address as text.
walletText :: String
walletText = T.unpack (renderAddress walletAddress)

paidFromThePlainOutput :: Carrier -> Spec
paidFromThePlainOutput carrier =
    it
        "a payment the plain output covers is paid from the plain output only"
        $ withHeld (Just carrier)
        $ \world -> do
            let asks = [ask payee 5000000 []]
            (code, _, _) <-
                runTree world (sendLine world (map recipientText asks) ["--yes"])
            code `shouldBe` ExitSuccess
            selectedBy (Just carrier) world
                `shouldReturn` [["small plain output"]]

refusedWhenOnlyTheCarrierCovers :: Carrier -> Spec
refusedWhenOnlyTheCarrierCovers carrier =
    it
        "a payment only that output could cover is refused with status 27, and nothing is signed, sent or written"
        $ withHeld (Just carrier)
        $ \world -> do
            let asks = [ask payee 50000000 []]
                bundle = worldDirectory world </> "refused.bundle"
            (code, out, err) <-
                runTree world (sendLine world (map recipientText asks) ["--yes"])
            (code, out) `shouldBe` (ExitFailure 27, "")
            err `shouldSatisfy` isInfixOf "short by"
            selectedBy (Just carrier) world `shouldReturn` []
            submissions world `shouldReturn` []
            (codeBundle, outBundle, _) <-
                runTree
                    world
                    ( ["send"]
                        <> concat [["--to", recipientText a] | a <- asks]
                        <> ["--bundle", bundle, "--from", walletText]
                        <> providerArguments
                        <> ["--yes"]
                    )
            (codeBundle, outBundle) `shouldBe` (ExitFailure 27, "")
            doesPathExist bundle `shouldReturn` False

{- | Controls: the harness can pass and can refuse, and what is held in
tokens stays selectable as it is today, its tokens going to the change.
-}
controls :: Spec
controls =
    describe "controls" $ do
        it
            "a wallet of plain outputs only pays what it covers from the largest"
            $ withHeld Nothing
            $ \world -> do
                let covered = [ask payee 5000000 []]
                (code, _, _) <-
                    runTree world (sendLine world (map recipientText covered) ["--yes"])
                code `shouldBe` ExitSuccess
                selectedBy Nothing world `shouldReturn` [["large plain output"]]
        it "a wallet of plain outputs only refuses what it does not cover" $
            withHeld Nothing $ \world -> do
                let beyond = [ask payee 500000000 []]
                (code, out, _) <-
                    runTree world (sendLine world (map recipientText beyond) ["--yes"])
                (code, out) `shouldBe` (ExitFailure 27, "")
        it
            "an output holding tokens stays selectable, its tokens going to the change"
            $ withHeld (Just Tokens)
            $ \world -> do
                let asks = [ask payee 50000000 []]
                (code, _, _) <-
                    runTree world (sendLine world (map recipientText asks) ["--yes"])
                code `shouldBe` ExitSuccess
                selectedBy (Just Tokens) world
                    `shouldReturn` [["large output with tokens"]]
                [body] <- sentTransactions world
                let returned =
                        [ out ^. valueTxOutL
                        | out <- toList (body ^. outputsTxBodyL)
                        , out ^. addrTxOutL == walletAddress
                        ]
                    tokensBack =
                        [ v
                        | v@(MaryValue _ (MultiAsset m)) <- returned
                        , not (Map.null m)
                        ]
                length tokensBack `shouldBe` 1
