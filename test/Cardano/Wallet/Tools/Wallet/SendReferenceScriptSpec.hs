{- |
Module      : Cardano.Wallet.Tools.Wallet.SendReferenceScriptSpec
Description : send never selects an output that carries a reference script or a datum
License     : Apache-2.0

A wallet's address can hold outputs that are not money: a deployed
reference script that other transactions read, or an output that carries
a datum. Spending one destroys what it carries. These specs state what
@send@ must do about it, through the real command against the fake chain
of the test suite, so that only the selection of the command is under
test:

* a payment the plain output covers is paid from the plain output only,
  the recipient receives exactly what was asked, and the change returns
  the rest;
* a payment only a carrier could cover is refused with status 27, with
  nothing handed to the submitter and no bundle written;
* an output that holds tokens stays selectable, and the change returns
  its tokens, exactly as before.

The record of a run is an 'Observation': what the command said and what
the chain was given. Each judgement is a function of an observation, and
each is also handed observations of wrong behaviour, which it must
refuse: a judgement that cannot fail proves nothing.

Whether the signer was asked to sign before a refusal is not observable
here: the command builds its signer itself and a signature leaves no
trace.
-}
module Cardano.Wallet.Tools.Wallet.SendReferenceScriptSpec (spec) where

import Cardano.Crypto.DSIGN (deriveVerKeyDSIGN)
import Cardano.Ledger.Api.Scripts.Data
    ( Data (..)
    , Datum (..)
    , dataToBinaryData
    , hashData
    )
import Cardano.Ledger.Api.Tx.Body
    ( feeTxBodyL
    , inputsTxBodyL
    , outputsTxBodyL
    )
import Cardano.Ledger.Api.Tx.Out
    ( TxOut
    , addrTxOutL
    , datumTxOutL
    , referenceScriptTxOutL
    , valueTxOutL
    )
import Cardano.Ledger.BaseTypes (StrictMaybe (..))
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Conway.Scripts
    ( AlonzoScript (..)
    , PlutusScript (..)
    )
import Cardano.Ledger.Core (Script, fromNativeScript)
import Cardano.Ledger.Keys (VKey (..), coerceKeyRole, hashKey)
import Cardano.Ledger.Mary.Value (MaryValue (..))
import Cardano.Ledger.Plutus.Language (Plutus (..), PlutusBinary (..))
import Cardano.Ledger.Shelley.Scripts (mkRequireSignature)
import Cardano.Ledger.TxIn (TxIn)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Foldable (toList)
import Data.List (isInfixOf)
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
                [ ReferenceScript
                , PlutusReferenceScript
                , InlineDatum
                , HashedDatum
                ]
            controls
            tokensStaySelectable
            theJudgementsCanFail

-- | What a large output of the wallet carries besides its value.
data Carrier
    = ReferenceScript
    | PlutusReferenceScript
    | InlineDatum
    | HashedDatum
    | Tokens

carrierName :: Carrier -> String
carrierName = \case
    ReferenceScript -> "a native reference script"
    PlutusReferenceScript -> "a Plutus reference script"
    InlineDatum -> "an inline datum"
    HashedDatum -> "a datum hash"
    Tokens -> "tokens"

nativeScript :: Script ConwayEra
nativeScript =
    fromNativeScript
        ( mkRequireSignature
            ( coerceKeyRole
                (hashKey (VKey (deriveVerKeyDSIGN fixedKey)))
            )
        )

-- | A Plutus V3 script by its bytes: the fake chain does not run it.
plutusScript :: Script ConwayEra
plutusScript =
    PlutusScript
        ( ConwayPlutusV3
            (Plutus (PlutusBinary (SBS.toShort (BS.replicate 96 7))))
        )

-- | The tokens the large output holds when it holds tokens.
heldTokens :: [((Int, Int), Integer)]
heldTokens = [((0, 0), 10)]

-- | The large output: a hundred ada and what the carrier adds.
largeOutput :: Maybe Carrier -> TxOut ConwayEra
largeOutput = \case
    Nothing -> walletOutput hundred
    Just ReferenceScript ->
        walletOutput hundred & referenceScriptTxOutL .~ SJust nativeScript
    Just PlutusReferenceScript ->
        walletOutput hundred & referenceScriptTxOutL .~ SJust plutusScript
    Just InlineDatum ->
        walletOutput hundred & datumTxOutL .~ Datum (dataToBinaryData datum)
    Just HashedDatum ->
        walletOutput hundred & datumTxOutL .~ DatumHash (hashData datum)
    Just Tokens -> walletOutput (maryValue 100000000 heldTokens)
  where
    hundred = maryValue 100000000 []
    datum = Data (PLC.I 42) :: Data ConwayEra

-- | The small output: ten ada and nothing else.
smallOutput :: TxOut ConwayEra
smallOutput = walletOutput (maryValue 10000000 [])

-- | The wallet's outputs: the large one, then the small plain one.
heldOutputs :: Maybe Carrier -> [(TxIn, TxOut ConwayEra)]
heldOutputs carrier =
    [(outputAt 0, largeOutput carrier), (outputAt 1, smallOutput)]

-- | A wallet of the two outputs.
withHeld :: Maybe Carrier -> (World -> IO a) -> IO a
withHeld carrier =
    withWorld [] $ \s ->
        s{fsAddressOutputs = [(walletBytes, heldOutputs carrier)]}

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

-- | What a run did: what the command said, and what the chain was given.
data Observation = Observation
    { obsExit :: ExitCode
    , obsOut :: String
    , obsErr :: String
    , obsSelected :: [[String]]
    -- ^ the inputs of each transaction the chain was given, by what they are
    , obsInputAda :: [Integer]
    -- ^ the ada of the inputs of each, in all
    , obsFee :: [Integer]
    -- ^ the fee of each
    , obsPaid :: [[MaryValue]]
    -- ^ the outputs of each at the recipient
    , obsReturned :: [[MaryValue]]
    -- ^ the outputs of each at the wallet
    , obsSubmitted :: Int
    -- ^ how many submissions the chain took
    }

-- | Run @send@ for a payment and observe it.
observe :: Maybe Carrier -> World -> [Ask] -> IO Observation
observe carrier world asks = do
    (code, out, err) <-
        runTree world (sendLine world (map recipientText asks) ["--yes"])
    bodies <- sentTransactions world
    submitted <- length <$> submissions world
    let outputsAt address body =
            [ out' ^. valueTxOutL
            | out' <- toList (body ^. outputsTxBodyL)
            , out' ^. addrTxOutL == address
            ]
        inputsOf body = Set.toList (body ^. inputsTxBodyL)
        adaOf ref =
            maybe
                0
                (\o -> let MaryValue (Coin c) _ = o ^. valueTxOutL in c)
                (lookup ref (heldOutputs carrier))
    pure
        Observation
            { obsExit = code
            , obsOut = out
            , obsErr = err
            , obsSelected = [map (labelOf carrier) (inputsOf b) | b <- bodies]
            , obsInputAda = [sum (map adaOf (inputsOf b)) | b <- bodies]
            , obsFee = [let Coin f = b ^. feeTxBodyL in f | b <- bodies]
            , obsPaid = map (outputsAt payee) bodies
            , obsReturned = map (outputsAt walletAddress) bodies
            , obsSubmitted = submitted
            }

{- | What a payment the plain output covers must come to: paid from the
plain output only, the recipient given exactly what was asked, and the
change the rest of what was spent less the fee, with the tokens the
inputs held.
-}
coveredProblems
    :: Integer
    -> [((Int, Int), Integer)]
    -> [String]
    -> Observation
    -> [String]
coveredProblems paying tokens spentLabels o =
    concat
        [ ["exit " <> show (obsExit o) | obsExit o /= ExitSuccess]
        , [ "inputs " <> show (obsSelected o)
          | obsSelected o /= [spentLabels]
          ]
        , [ "recipient got " <> show (obsPaid o)
          | obsPaid o /= [[maryValue paying []]]
          ]
        , [ "fee " <> show (obsFee o)
          | any (<= 0) (obsFee o) || length (obsFee o) /= 1
          ]
        , [ "change " <> show (obsReturned o)
          | obsReturned o /= expectedChange
          ]
        ]
  where
    expectedChange =
        [ [maryValue (ada - paying - fee) tokens]
        | (ada, fee) <- zip (obsInputAda o) (obsFee o)
        ]

{- | What a payment only a carrier could cover must come to: status 27,
nothing on standard output, the shortfall named, nothing handed to the
submitter, and no bundle written by the same payment asked for a bundle.
-}
refusedProblems :: Observation -> (ExitCode, String, Bool) -> [String]
refusedProblems o (bundleExit, bundleOut, bundleWritten) =
    concat
        [ ["exit " <> show (obsExit o) | obsExit o /= ExitFailure 27]
        , ["stdout " <> show (obsOut o) | not (null (obsOut o))]
        , ["no shortfall named" | not ("short by" `isInfixOf` obsErr o)]
        , ["inputs " <> show (obsSelected o) | not (null (obsSelected o))]
        , ["submissions " <> show (obsSubmitted o) | obsSubmitted o /= 0]
        , ["bundle exit " <> show bundleExit | bundleExit /= ExitFailure 27]
        , ["bundle stdout " <> show bundleOut | not (null bundleOut)]
        , ["a bundle was written" | bundleWritten]
        ]

-- | The wallet's address as text.
walletText :: String
walletText = T.unpack (renderAddress walletAddress)

paidFromThePlainOutput :: Carrier -> Spec
paidFromThePlainOutput carrier =
    it
        "a payment the plain output covers is paid from the plain output only, exactly, with the rest as change"
        $ withHeld (Just carrier)
        $ \world -> do
            o <- observe (Just carrier) world [ask payee 5000000 []]
            coveredProblems 5000000 [] ["small plain output"] o
                `shouldBe` []

{- | The same payment asked for a bundle: a refusal leaves nothing on
disk. The exit, the standard output and whether the file exists.
-}
bundleRun :: World -> [Ask] -> IO (ExitCode, String, Bool)
bundleRun world asks = do
    let bundle = worldDirectory world </> "refused.bundle"
    (code, out, _) <-
        runTree
            world
            ( ["send"]
                <> concat [["--to", recipientText a] | a <- asks]
                <> ["--bundle", bundle, "--from", walletText]
                <> providerArguments
                <> ["--yes"]
            )
    written <- doesPathExist bundle
    pure (code, out, written)

refusedWhenOnlyTheCarrierCovers :: Carrier -> Spec
refusedWhenOnlyTheCarrierCovers carrier =
    it
        "a payment only that output could cover is refused with status 27, and nothing is handed to the submitter or written"
        $ withHeld (Just carrier)
        $ \world -> do
            let asks = [ask payee 50000000 []]
            o <- observe (Just carrier) world asks
            bundle <- bundleRun world asks
            refusedProblems o bundle `shouldBe` []

{- | Controls: a wallet of plain outputs only passes and refuses where
it should, so the harness can pass.
-}
controls :: Spec
controls =
    describe "controls: a wallet of plain outputs only" $ do
        it
            "pays what it covers from the largest, exactly, with the rest as change"
            $ withHeld Nothing
            $ \world -> do
                o <- observe Nothing world [ask payee 5000000 []]
                coveredProblems 5000000 [] ["large plain output"] o
                    `shouldBe` []
        it "refuses what it does not cover" $
            withHeld Nothing $ \world -> do
                let asks = [ask payee 500000000 []]
                o <- observe Nothing world asks
                bundle <- bundleRun world asks
                refusedProblems o bundle `shouldBe` []

{- | Tokens stay selectable, exactly as today: an output that holds tokens
pays what only it covers, and the change returns the tokens, their
identity and quantity unchanged.
-}
tokensStaySelectable :: Spec
tokensStaySelectable =
    describe "an output holding tokens"
        $ it
            "is selected for a payment only it covers, and the change returns its tokens"
        $ withHeld (Just Tokens)
        $ \world -> do
            o <- observe (Just Tokens) world [ask payee 50000000 []]
            coveredProblems
                50000000
                heldTokens
                ["large output with tokens"]
                o
                `shouldBe` []

{- | Each judgement is handed what it must refuse: a payment of 4 ada
where 5 were asked, the carrier spent, a change that is not the rest, a
refusal that reached the submitter, a bundle that was written.
-}
theJudgementsCanFail :: Spec
theJudgementsCanFail =
    describe "the judgements refuse wrong behaviour" $ do
        let good =
                Observation
                    { obsExit = ExitSuccess
                    , obsOut = "id\n"
                    , obsErr = ""
                    , obsSelected = [["small plain output"]]
                    , obsInputAda = [10000000]
                    , obsFee = [165633]
                    , obsPaid = [[maryValue 5000000 []]]
                    , obsReturned =
                        [[maryValue (10000000 - 5000000 - 165633) []]]
                    , obsSubmitted = 1
                    }
            refused =
                good
                    { obsExit = ExitFailure 27
                    , obsOut = ""
                    , obsErr = "short by 1 ada"
                    , obsSelected = []
                    , obsInputAda = []
                    , obsFee = []
                    , obsPaid = []
                    , obsReturned = []
                    , obsSubmitted = 0
                    }
            clean = (ExitFailure 27, "", False)
            covered = coveredProblems 5000000 [] ["small plain output"]
        it "accept the right behaviour" $ do
            covered good `shouldBe` []
            refusedProblems refused clean `shouldBe` []
        it "refuses a payment of 4 ada where 5 were asked" $
            covered
                good
                    { obsPaid = [[maryValue 4000000 []]]
                    , obsReturned =
                        [[maryValue (10000000 - 4000000 - 165633) []]]
                    }
                `shouldNotBe` []
        it "refuses the carrier spent in place of the plain output" $
            covered good{obsSelected = [["large output with a datum hash"]]}
                `shouldNotBe` []
        it "refuses a change that is not the rest" $
            covered good{obsReturned = [[maryValue 1 []]]} `shouldNotBe` []
        it "refuses a payment made of two transactions" $
            covered
                good
                    { obsSelected = replicate 2 ["small plain output"]
                    , obsInputAda = replicate 2 10000000
                    , obsFee = replicate 2 165633
                    , obsPaid = replicate 2 [maryValue 5000000 []]
                    , obsReturned =
                        replicate 2 [maryValue (10000000 - 5000000 - 165633) []]
                    }
                `shouldNotBe` []
        it "refuses a change that loses the tokens the inputs held" $
            coveredProblems
                50000000
                heldTokens
                ["large output with tokens"]
                good
                    { obsSelected = [["large output with tokens"]]
                    , obsInputAda = [100000000]
                    , obsPaid = [[maryValue 50000000 []]]
                    , obsReturned =
                        [[maryValue (100000000 - 50000000 - 165633) []]]
                    }
                `shouldNotBe` []
        it "refuses a refusal that reached the submitter" $
            refusedProblems refused{obsSubmitted = 1} clean `shouldNotBe` []
        it "refuses a refusal with another status" $
            refusedProblems refused{obsExit = ExitFailure 1} clean
                `shouldNotBe` []
        it "refuses a bundle that was written" $
            refusedProblems refused (ExitFailure 27, "", True)
                `shouldNotBe` []
        it "refuses a refusal that did not say how much was missing" $
            refusedProblems refused{obsErr = "no"} clean `shouldNotBe` []
