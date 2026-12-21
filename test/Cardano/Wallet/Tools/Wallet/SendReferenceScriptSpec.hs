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

The signer of the command is one that counts the signatures it is asked
for: a refusal asks for none, and a payment asks for at least one.
-}
module Cardano.Wallet.Tools.Wallet.SendReferenceScriptSpec (spec) where

import Cardano.Crypto.DSIGN (deriveVerKeyDSIGN)
import Cardano.Ledger.Api.Scripts.Data
    ( Data (..)
    , Datum (..)
    , dataToBinaryData
    , hashData
    )
import Cardano.Ledger.Api.Tx (bodyTxL)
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
import Cardano.Ledger.Mary.Value (MaryValue (..), MultiAsset)
import Cardano.Ledger.Plutus.Language (Plutus (..), PlutusBinary (..))
import Cardano.Ledger.Shelley.Scripts (mkRequireSignature)
import Cardano.Ledger.TxIn (TxIn)
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , BundleTransaction (..)
    , decodeBundle
    )
import Cardano.Wallet.Tools.Ledger.Envelope
    ( decodeTransactionEnvelope
    )
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Foldable (toList)
import Data.List (isInfixOf, zip4)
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
                        bundleNeverNamesIt carrier
                        refusedWhenOnlyTheCarrierCovers carrier
                )
                [ ReferenceScript
                , PlutusReferenceScript
                , InlineDatum
                , HashedDatum
                ]
            controls
            tokensStaySelectable
            tokenOnlyInACarrier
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
    , obsSigned :: Int
    -- ^ how many signatures the signer of the command was asked for
    , obsSubmitted :: Int
    -- ^ how many submissions the chain took
    }

-- | Run @send@ for a payment and observe it.
observe :: Maybe Carrier -> World -> [Ask] -> IO Observation
observe carrier world asks = do
    ((code, out, err), signed) <-
        runTreeCounting
            world
            (sendLine world (map recipientText asks) ["--yes"])
    bodies <- sentTransactions world
    submitted <- length <$> submissions world
    let outputsAt address body =
            [ out' ^. valueTxOutL
            | out' <- toList (body ^. outputsTxBodyL)
            , out' ^. addrTxOutL == address
            ]
        inputsOf body = Set.toList (body ^. inputsTxBodyL)
        heldAda ref =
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
            , obsInputAda = [sum (map heldAda (inputsOf b)) | b <- bodies]
            , obsFee = [let Coin f = b ^. feeTxBodyL in f | b <- bodies]
            , obsPaid = map (outputsAt payee) bodies
            , obsReturned = map (outputsAt walletAddress) bodies
            , obsSigned = signed
            , obsSubmitted = submitted
            }

-- | What a judgement checks, one kind of fault each.
data Kind
    = ExitStatus
    | Transactions
    | Inputs
    | Recipient
    | Fee
    | AdaBalance
    | TokensBack
    | Stdout
    | Shortfall
    | Signed
    | NotSigned
    | Submitted
    | BundleStatus
    | BundleStdout
    | BundleWritten
    deriving (Eq, Show)

-- | A fault found in a run: its kind, and what was seen.
data Problem = Problem Kind String
    deriving (Eq, Show)

kindOf :: Problem -> Kind
kindOf (Problem kind _) = kind

adaOf :: MaryValue -> Integer
adaOf (MaryValue (Coin c) _) = c

tokensOf :: MaryValue -> MultiAsset
tokensOf (MaryValue _ m) = m

{- | What a payment the plain output covers must come to: one transaction,
paid from the plain output only, the recipient given exactly what was
asked, a fee, nothing lost (the ada of the inputs is what the recipient
and the change hold and the fee), and the tokens of the inputs in the
change.
-}
coveredProblems
    :: Integer
    -> [((Int, Int), Integer)]
    -> [String]
    -> Observation
    -> [Problem]
coveredProblems paying tokens spentLabels o =
    concat
        [ [Problem ExitStatus (show (obsExit o)) | obsExit o /= ExitSuccess]
        , [ Problem Transactions (show (length (obsSelected o)))
          | length (obsSelected o) /= 1
          ]
        , [Problem Inputs (show s) | s <- obsSelected o, s /= spentLabels]
        , [ Problem Recipient (show p)
          | p <- obsPaid o
          , p /= [maryValue paying []]
          ]
        , [Problem Fee (show f) | f <- obsFee o, f <= 0]
        , [Problem NotSigned (show (obsSigned o)) | obsSigned o <= 0]
        , [ Problem AdaBalance (show (inputs, paid, returned, fee))
          | (inputs, paid, returned, fee) <-
                zip4
                    (obsInputAda o)
                    (map (sum . map adaOf) (obsPaid o))
                    (map (sum . map adaOf) (obsReturned o))
                    (obsFee o)
          , inputs /= paid + returned + fee
          ]
        , [ Problem TokensBack (show r)
          | r <- obsReturned o
          , map tokensOf r /= [tokensOf (maryValue 0 tokens)]
          ]
        ]

{- | What a payment only a carrier could cover must come to: status 27,
nothing on standard output, the shortfall named, no input selected,
nothing handed to the submitter, and no bundle written by the same
payment asked for a bundle (with status 27 and nothing on standard
output as well).
-}
refusedProblems
    :: Observation -> (ExitCode, String, Bool) -> [Problem]
refusedProblems o (bundleExit, bundleOut, bundleWritten) =
    concat
        [ [Problem ExitStatus (show (obsExit o)) | obsExit o /= ExitFailure 27]
        , [Problem Stdout (obsOut o) | not (null (obsOut o))]
        , [Problem Shortfall (obsErr o) | not ("short by" `isInfixOf` obsErr o)]
        , [Problem Inputs (show (obsSelected o)) | not (null (obsSelected o))]
        , [Problem Signed (show (obsSigned o)) | obsSigned o /= 0]
        , [ Problem Submitted (show (obsSubmitted o))
          | obsSubmitted o /= 0
          ]
        , [ Problem BundleStatus (show bundleExit)
          | bundleExit /= ExitFailure 27
          ]
        , [Problem BundleStdout bundleOut | not (null bundleOut)]
        , [Problem BundleWritten "the file exists" | bundleWritten]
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

{- | A payment the plain output covers, asked for a bundle for an external
signer: the transaction it carries spends the plain output only.
-}
bundleNeverNamesIt :: Carrier -> Spec
bundleNeverNamesIt carrier =
    it "a bundle for an external signer spends the plain output only" $
        withHeld (Just carrier) $ \world -> do
            let file = worldDirectory world </> "paid.bundle"
            (code, _, err) <-
                runTree
                    world
                    ( ["send"]
                        <> ["--to", recipientText (ask payee 5000000 [])]
                        <> ["--bundle", file, "--from", walletText]
                        <> providerArguments
                        <> ["--yes"]
                    )
            (code, err) `shouldBe` (ExitSuccess, err)
            bundle <-
                BS.readFile file >>= either (fail . show) pure . decodeBundle
            let spent tx =
                    either
                        (const ["the envelope is not a transaction"])
                        ( \t ->
                            map
                                (labelOf (Just carrier))
                                (Set.toList (t ^. bodyTxL . inputsTxBodyL))
                        )
                        (decodeTransactionEnvelope (bundleTxEnvelope tx))
            map spent (toList (bundleTransactions bundle))
                `shouldBe` [["small plain output"]]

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

{- | A token held only in an output that carries a datum is not held by the
wallet as far as the payment goes: the refusal says so, and does not say
the wallet holds none of it at all.
-}
tokenOnlyInACarrier :: Spec
tokenOnlyInACarrier =
    describe "a token held only in an output carrying a datum" $
        it "is refused as held by none of the outputs the wallet can spend" $
            withWorld [] (\s -> s{fsAddressOutputs = [(walletBytes, held)]}) $
                \world -> do
                    o <- observe Nothing world [ask payee 5000000 heldTokens]
                    obsExit o `shouldBe` ExitFailure 27
                    obsErr o
                        `shouldSatisfy` isInfixOf
                            "the wallet holds none of"
                    obsErr o
                        `shouldSatisfy` isInfixOf "in outputs it can spend"
                    obsSigned o `shouldBe` 0
  where
    held =
        [
            ( outputAt 0
            , walletOutput (maryValue 100000000 heldTokens)
                & datumTxOutL
                    .~ DatumHash (hashData (Data (PLC.I 42) :: Data ConwayEra))
            )
        , (outputAt 1, smallOutput)
        ]

{- | Each judgement is handed wrong behaviour that differs from the right
one by one fault, and must report that fault and no other.
-}
theJudgementsCanFail :: Spec
theJudgementsCanFail =
    describe "the judgements refuse wrong behaviour, one fault at a time" $ do
        let fee = 165633
            good =
                Observation
                    { obsExit = ExitSuccess
                    , obsOut = "id\n"
                    , obsErr = ""
                    , obsSelected = [["small plain output"]]
                    , obsInputAda = [10000000]
                    , obsFee = [fee]
                    , obsPaid = [[maryValue 5000000 []]]
                    , obsReturned = [[maryValue (10000000 - 5000000 - fee) []]]
                    , obsSigned = 1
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
                    , obsSigned = 0
                    , obsSubmitted = 0
                    }
            clean = (ExitFailure 27, "", False)
            covered = coveredProblems 5000000 [] ["small plain output"]
            onlyCovered kind o = map kindOf (covered o) `shouldBe` [kind]
            onlyRefused kind o b = map kindOf (refusedProblems o b) `shouldBe` [kind]
            withTokens =
                coveredProblems
                    50000000
                    heldTokens
                    ["large output with tokens"]
            tokenGood =
                good
                    { obsSelected = [["large output with tokens"]]
                    , obsInputAda = [100000000]
                    , obsPaid = [[maryValue 50000000 []]]
                    , obsReturned =
                        [[maryValue (100000000 - 50000000 - fee) heldTokens]]
                    }
        it "accept the right behaviour" $ do
            covered good `shouldBe` []
            withTokens tokenGood `shouldBe` []
            refusedProblems refused clean `shouldBe` []
        it "report the status alone" $
            onlyCovered ExitStatus good{obsExit = ExitFailure 1}
        it "report the number of transactions alone" $
            onlyCovered
                Transactions
                good
                    { obsSelected = replicate 2 ["small plain output"]
                    , obsInputAda = replicate 2 10000000
                    , obsFee = replicate 2 fee
                    , obsPaid = replicate 2 [maryValue 5000000 []]
                    , obsReturned =
                        replicate 2 [maryValue (10000000 - 5000000 - fee) []]
                    }
        it "report the carrier spent in place of the plain output alone" $
            onlyCovered
                Inputs
                good{obsSelected = [["large output with a datum hash"]]}
        it
            "report an underpaid recipient alone, the change holding the difference"
            $ onlyCovered
                Recipient
                good
                    { obsPaid = [[maryValue 4000000 []]]
                    , obsReturned =
                        [[maryValue (10000000 - 4000000 - fee) []]]
                    }
        it "report a missing fee alone, the change holding it" $
            onlyCovered
                Fee
                good
                    { obsFee = [0]
                    , obsReturned = [[maryValue (10000000 - 5000000) []]]
                    }
        it "report a change short by one lovelace alone" $
            onlyCovered
                AdaBalance
                good{obsReturned = [[maryValue (10000000 - 5000000 - fee - 1) []]]}
        it "report tokens lost from the change alone, the ada kept" $
            map
                kindOf
                ( withTokens
                    tokenGood
                        { obsReturned =
                            [[maryValue (100000000 - 50000000 - fee) []]]
                        }
                )
                `shouldBe` [TokensBack]
        it "report a payment the signer was never asked to sign alone" $
            onlyCovered NotSigned good{obsSigned = 0}
        it "report a refusal with another status alone" $
            onlyRefused ExitStatus refused{obsExit = ExitFailure 1} clean
        it "report a refusal that printed on standard output alone" $
            onlyRefused Stdout refused{obsOut = "id\n"} clean
        it "report a refusal that did not say how much was missing alone" $
            onlyRefused Shortfall refused{obsErr = "no"} clean
        it "report a refusal that selected an input alone" $
            onlyRefused
                Inputs
                refused{obsSelected = [["small plain output"]]}
                clean
        it "report a refusal that asked the signer to sign alone" $
            onlyRefused Signed refused{obsSigned = 1} clean
        it "report a refusal that reached the submitter alone" $
            onlyRefused Submitted refused{obsSubmitted = 1} clean
        it "report a bundle run with another status alone" $
            onlyRefused BundleStatus refused (ExitFailure 1, "", False)
        it "report a bundle run that printed alone" $
            onlyRefused BundleStdout refused (ExitFailure 27, "id\n", False)
        it "report a bundle that was written alone" $
            onlyRefused BundleWritten refused (ExitFailure 27, "", True)
