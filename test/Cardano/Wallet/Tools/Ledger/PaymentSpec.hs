{- |
Module      : Cardano.Wallet.Tools.Ledger.PaymentSpec
Description : Tests for the ledger instantiation of payment selection.
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The expected values come from the ledger: the minimum ada of an output
from @getMinCoinTxOut@, the minimum fee from @getMinFeeTx@ on the
transaction signed with a real key, the addresses from the ledger's own
serialisation. The scenarios are a wallet of outputs holding ada and
tokens and the recipients that ask for ada and tokens.
-}
module Cardano.Wallet.Tools.Ledger.PaymentSpec
    ( spec
    ) where

import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Address (Addr)
import Cardano.Ledger.Api.Tx (getMinFeeTx, mkBasicTx)
import Cardano.Ledger.Api.Tx.Body
    ( feeTxBodyL
    , inputsTxBodyL
    , outputsTxBodyL
    )
import Cardano.Ledger.Api.Tx.Out
    ( TxOut
    , addrTxOutL
    , coinTxOutL
    , getMinCoinTxOut
    , valueTxOutL
    )
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Hashes (ScriptHash (..))
import Cardano.Ledger.Mary.Value
    ( AssetName (..)
    , MaryValue (..)
    , PolicyID (..)
    )
import Cardano.Ledger.Tools (ensureMinCoinTxOut)
import Cardano.Ledger.TxIn (TxIn)
import Cardano.Wallet.Tools.Ledger.Payment hiding
    ( renderAda
    , renderAsset
    )
import Cardano.Wallet.Tools.Ledger.Witness
    ( assembleWitnessed
    , detachedWitness
    )
import Cardano.Wallet.Tools.Selection.Strategy
    ( Draft (..)
    , Shortfall (..)
    , Value
    , valueFromParts
    )
import Data.ByteString.Short qualified as SBS
import Data.Either (isLeft, isRight)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Lens.Micro ((&), (.~), (^.))
import Support.Ledger (fixedKey, hexTextOf)
import Support.Payment
import Test.Hspec
import Test.QuickCheck
import Text.Printf (printf)

spec :: Spec
spec = describe "buildPayment" $ do
    describe "fee covers the signed transaction"
        $ it
            "declares at least the ledger minimum fee of the body with its key witness"
        $ forAll genPaymentScenario
        $ \sc ->
            built sc $ \payment ->
                let body = paymentBody payment
                    tx = mkBasicTx body
                    signed =
                        assembleWitnessed tx [detachedWitness fixedKey tx]
                    Coin fee = body ^. feeTxBodyL
                    Coin least = getMinFeeTx testParams signed 0
                in  counterexample (show (fee, least)) $
                        fee >= least

    describe "raises every output to the ledger minimum" $ do
        it
            "gives each recipient output at least its minimum ada and the tokens asked"
            $ forAll genPaymentScenario
            $ \sc ->
                built sc $ \payment ->
                    pairUp (recipientOutputs sc payment) (askedOf sc) $ \rows ->
                        conjoin
                            [ counterexample (show (out, asked)) $
                                out ^. addrTxOutL === addr
                                    .&&. out ^. coinTxOutL
                                        >= getMinCoinTxOut testParams out
                                    .&&. out ^. coinTxOutL
                                        >= Coin (lovelaceIn asked)
                                    .&&. tokensIn (out ^. valueTxOutL)
                                        === tokensIn asked
                            | (out, (addr, asked)) <- rows
                            ]
        it "raises no further than the minimum" $
            forAll genPaymentScenario $ \sc ->
                built sc $ \payment ->
                    pairUp (recipientOutputs sc payment) (askedOf sc) $ \rows ->
                        conjoin
                            [ counterexample (show (out, asked)) $
                                out ^. coinTxOutL == Coin (lovelaceIn asked)
                                    .||. lessOne out
                            | (out, (_, asked)) <- rows
                            ]

    describe "gives change its minimum" $ do
        it
            "returns every leftover token to the wallet with at least its minimum ada"
            $ forAll genPaymentScenario
            $ \sc ->
                built sc $ \payment ->
                    let outs = outputsOf payment
                        recipientCount = length (psRecipients sc)
                        change = drop recipientCount outs
                        leftover =
                            tokensIn (spentOf sc payment)
                                `minus` tokensIn (mconcat (map snd (askedOf sc)))
                    in  case change of
                            [out] ->
                                counterexample (show out) $
                                    out ^. addrTxOutL === walletAddress
                                        .&&. out ^. coinTxOutL
                                            >= getMinCoinTxOut testParams out
                                        .&&. tokensIn (out ^. valueTxOutL)
                                            === leftover
                            [] ->
                                counterexample "no change" $
                                    leftover === Map.empty
                            _ -> counterexample "two change outputs" False
        it
            "gives a change exactly when one stands for the outputs it spends, at the fee the ledger settles on, else says the rest is dust"
            $ forAll genPaymentScenario
            $ \sc ->
                built sc $ \payment ->
                    let summary = paymentView payment
                        body = paymentBody payment
                        tx = mkBasicTx body
                        signed = assembleWitnessed tx [detachedWitness fixedKey tx]
                        spent =
                            [ (ref, out)
                            | ref <- Set.toList (body ^. inputsTxBodyL)
                            , Just out <- [Map.lookup ref (psWallet sc)]
                            ]
                        (ledgerFee, stands) = ledgerChange spent (askedOf sc)
                        Coin fee = body ^. feeTxBodyL
                    in  counterexample (show (summary, ledgerFee, stands)) $
                            (isJust (summaryChange summary) === stands)
                                .&&. ( if stands
                                        then
                                            summaryFeeDust summary === Coin 0
                                                .&&. fee === ledgerFee
                                        else
                                            summaryFeeDust summary
                                                === (body ^. feeTxBodyL)
                                                    <-> getMinFeeTx testParams signed 0
                                     )

    describe "satisfies what the selection asks of its arithmetic" $ do
        it
            "quotes a minimum fee that never decreases as the declared fee or the ada of the change grows, and stays under the quote at the widest coins"
            $ forAll genPaymentScenario
            $ \sc ->
                built sc $ \payment ->
                    forAll genCoin $ \a ->
                        forAll genCoin $ \b ->
                            forAll genCoin $ \other ->
                                let (low, high) = (min a b, max a b)
                                    quote fee change =
                                        minimumFee
                                            testParams
                                            walletAddress
                                            (draftOfPayment payment fee change)
                                    widest = 2 ^ (64 :: Int) - 1
                                in  counterexample (show (low, high, other)) $
                                        quote low other <= quote high other
                                            .&&. quote other low <= quote other high
                                            .&&. quote high high
                                                <= quote widest widest
        it
            "needs a change minimum that never decreases with its ada, and that a change reaching it keeps reaching as it holds more ada"
            $ forAll genPaymentScenario
            $ \sc ->
                built sc $ \payment ->
                    forAll genCoin $ \a ->
                        forAll genCoin $ \b ->
                            let (low, high) = (min a b, max a b)
                                minimumOf c =
                                    minimumAda
                                        testParams
                                        walletAddress
                                        (changeValueOf payment c)
                            in  counterexample (show (low, high)) $
                                    minimumOf low <= minimumOf high
                                        .&&. (low < minimumOf low .||. high >= minimumOf high)

    describe "conserves value" $
        it "spends exactly what it sends, keeps and pays, asset by asset" $
            forAll genPaymentScenario $ \sc ->
                built sc $ \payment ->
                    let sent = mconcat (map (^. valueTxOutL) (outputsOf payment))
                        Coin fee = paymentBody payment ^. feeTxBodyL
                    in  spentOf sc payment === sent <> maryValue fee []

    describe "chooses inputs by what they hold"
        $ it
            "spends the output holding a requested token though a large output pays the ada"
        $ do
            let holder = walletOutput (maryValue 1_500_000 [((1, 1), 10)])
                wallet =
                    Map.fromList
                        [ (outputAt 0, walletOutput (maryValue 900_000_000 []))
                        , (outputAt 1, holder)
                        ]
                asked =
                    [ Recipient
                        payee
                        (maryValue 5_000_000 [((1, 1), 10)])
                    ]
            fmap
                (Set.toList . (^. inputsTxBodyL) . paymentBody)
                (buildPayment testParams walletAddress wallet asked)
                `shouldBe` Right [outputAt 0, outputAt 1]

    describe "pays what one output can pay" $ do
        it
            "pays exactly with the plain output when another output holds an unrelated token at its own minimum"
            $ do
                let (sent, fee) = independentNeed payee 5_000_000
                    tokenOutput =
                        ensureMinCoinTxOut
                            testParams
                            (walletOutput (maryValue 0 [((1, 1), 1)]))
                    wallet =
                        Map.fromList
                            [ (outputAt 0, walletOutput (maryValue (sent + fee) []))
                            , (outputAt 1, tokenOutput)
                            ]
                fmap
                    ( \p ->
                        ( Set.toList (paymentBody p ^. inputsTxBodyL)
                        , length (outputsOf p)
                        , paymentBody p ^. feeTxBodyL
                        )
                    )
                    ( buildPayment
                        testParams
                        walletAddress
                        wallet
                        [Recipient payee (maryValue 5_000_000 [])]
                    )
                    `shouldBe` Right ([outputAt 0], 1, Coin fee)
        it
            "builds the same payment when an unrelated token output of little ada is added"
            $ forAll genPaymentScenario
            $ \sc ->
                let extra = walletOutput (maryValue 1_000_000 [((9, 1), 3)])
                    alone =
                        buildPayment testParams walletAddress (psWallet sc) (recipientsOf sc)
                in  case alone of
                        Right _ ->
                            buildPayment
                                testParams
                                walletAddress
                                (Map.insert (outputAt 100) extra (psWallet sc))
                                (recipientsOf sc)
                                === alone
                        Left _ -> property True

    describe "is deterministic" $
        it "builds the same body whatever order the wallet was listed in" $
            forAll genPaymentScenario $ \sc ->
                let order = psWalletOrder sc
                    reordered =
                        Map.fromList
                            [ (ref, out)
                            | ref <- order
                            , Just out <- [Map.lookup ref (psWallet sc)]
                            ]
                in  buildPayment testParams walletAddress reordered (recipientsOf sc)
                        === buildPayment
                            testParams
                            walletAddress
                            (psWallet sc)
                            (recipientsOf sc)

    describe "refuses" $ do
        it "a payment to nobody" $
            buildPayment
                testParams
                walletAddress
                (Map.singleton (outputAt 0) (walletOutput (maryValue 10_000_000 [])))
                []
                `shouldBe` Left NoRecipients
        it "a negative request, naming its address" $ do
            let asked = [Recipient payee (maryValue (-1) [])]
            buildPayment
                testParams
                walletAddress
                (Map.singleton (outputAt 0) (walletOutput (maryValue 10_000_000 [])))
                asked
                `shouldBe` Left (NonPositiveRequest payee)
        it
            "an ada request the wallet cannot meet, naming the ada the ledger's own minimum and fee make it short of"
            $ forAll genSingleOutputShort
            $ \sc ->
                case ( buildPayment testParams walletAddress (psWallet sc) (recipientsOf sc)
                     , askedOf sc
                     ) of
                    (Left (Insufficient s), [(addr, asked)]) ->
                        let held =
                                sum [lovelaceIn (out ^. valueTxOutL) | out <- Map.elems (psWallet sc)]
                            (sent, fee) = independentNeed addr (lovelaceIn asked)
                        in  counterexample (show (s, sent, fee, held)) $
                                shortfallAda s === sent + fee - held
                                    .&&. shortfallAdded s === sent + fee - lovelaceIn asked
                    other -> counterexample (show other) False
        it
            "an exact payment one lovelace short, whatever token output the wallet also holds, is one short"
            $ do
                let (sent, fee) = independentNeed payee 5_000_000
                    tokenOutput =
                        ensureMinCoinTxOut
                            testParams
                            (walletOutput (maryValue 0 [((1, 1), 1)]))
                    wallet =
                        Map.fromList
                            [ (outputAt 0, walletOutput (maryValue (sent + fee - 1) []))
                            , (outputAt 1, tokenOutput)
                            ]
                fmap
                    shortfallAda
                    ( either
                        ( \case
                            Insufficient s -> Right s
                            other -> Left (show other)
                        )
                        (const (Left "paid"))
                        ( buildPayment
                            testParams
                            walletAddress
                            wallet
                            [Recipient payee (maryValue 5_000_000 [])]
                        )
                    )
                    `shouldBe` Right 1
        it
            "a token the wallet holds none of, and one it holds too little of, apart"
            $ do
                let wallet =
                        Map.singleton
                            (outputAt 0)
                            (walletOutput (maryValue 50_000_000 [((1, 1), 2)]))
                    asked =
                        [ Recipient
                            payee
                            (maryValue 3_000_000 [((1, 1), 5), ((2, 1), 1)])
                        ]
                buildPayment testParams walletAddress wallet asked
                    `shouldBe` Left
                        ( Insufficient
                            Shortfall
                                { shortfallAda = 0
                                , shortfallAdded = 0
                                , shortfallTokens = Map.fromList [(tokenKey (1, 1), 3)]
                                , shortfallUnknown = Set.fromList [tokenKey (2, 1)]
                                }
                        )

    describe "summarises what leaves the wallet" $ do
        it
            "has one line for each recipient, in order, with its address and what it receives"
            $ forAll genPaymentScenario
            $ \sc ->
                built sc $ \payment ->
                    sendLines payment $ \sends ->
                        pairUp (recipientOutputs sc payment) (askedOf sc) $ \rows ->
                            pairUp sends rows $ \lined ->
                                conjoin
                                    [ counterexample (show (l, addr)) $
                                        renderAddress addr `T.isInfixOf` l
                                            .&&. renderValue (out ^. valueTxOutL) `T.isInfixOf` l
                                    | (l, (out, (addr, _))) <- lined
                                    ]
        it
            "shows each line's own requested ada next to a raised amount, and only then"
            $ forAll genPaymentScenario
            $ \sc ->
                built sc $ \payment ->
                    sendLines payment $ \sends ->
                        pairUp (recipientOutputs sc payment) (askedOf sc) $ \rows ->
                            pairUp sends rows $ \lined ->
                                conjoin
                                    [ counterexample (show (l, asked)) $
                                        let raised = out ^. coinTxOutL /= Coin (lovelaceIn asked)
                                        in  ("requested" `T.isInfixOf` l) === raised
                                                .&&. (not raised || renderAda (lovelaceIn asked) `T.isInfixOf` l)
                                    | (l, (out, (_, asked))) <- lined
                                    ]
        it
            "keeps two requests to one address apart, each shown with its own amount"
            $ do
                let asked =
                        [ Recipient payee (maryValue 1 [])
                        , Recipient payee (maryValue 2 [])
                        ]
                    wallet =
                        Map.singleton
                            (outputAt 0)
                            (walletOutput (maryValue 50_000_000 []))
                fmap
                    (filter ("send " `T.isPrefixOf`) . paymentSummary)
                    (buildPayment testParams walletAddress wallet asked)
                    `shouldSatisfy` \case
                        Right [first', second'] ->
                            "requested 0.000001 ada" `T.isInfixOf` first'
                                && not ("requested 0.000002 ada" `T.isInfixOf` first')
                                && "requested 0.000002 ada" `T.isInfixOf` second'
                                && not ("requested 0.000001 ada" `T.isInfixOf` second')
                        _ -> False
        it "shows the fee, the change and the total leaving the wallet" $
            forAll genPaymentScenario $ \sc ->
                built sc $ \payment ->
                    let ls = paymentSummary payment
                        outs = outputsOf payment
                        recipientCount = length (psRecipients sc)
                        Coin fee = paymentBody payment ^. feeTxBodyL
                        leaving =
                            mconcat (map (^. valueTxOutL) (take recipientCount outs))
                                <> maryValue fee []
                        change = drop recipientCount outs
                        tx = mkBasicTx (paymentBody payment)
                        signed = assembleWitnessed tx [detachedWitness fixedKey tx]
                        Coin least = getMinFeeTx testParams signed 0
                        dust = if null change then fee - least else 0
                    in  counterexample (show ls) $
                            any
                                ( \l ->
                                    "fee " `T.isPrefixOf` l
                                        && renderAda fee `T.isInfixOf` l
                                        && ("includes" `T.isInfixOf` l) == (dust > 0)
                                        && (dust == 0 || renderAda dust `T.isInfixOf` l)
                                )
                                ls
                                .&&. any
                                    ( \l ->
                                        "total leaving the wallet" `T.isPrefixOf` l
                                            && renderValue leaving `T.isInfixOf` l
                                    )
                                    ls
                                .&&. case change of
                                    [out] ->
                                        any
                                            ( \l ->
                                                "change " `T.isPrefixOf` l
                                                    && renderValue (out ^. valueTxOutL) `T.isInfixOf` l
                                            )
                                            ls
                                    _ -> any ("no change" `T.isPrefixOf`) ls

    describe "the generated scenarios" $
        it "reach every outcome the properties reason about" $
            checkCoverage $
                forAll genPaymentScenario $ \sc ->
                    let r =
                            buildPayment testParams walletAddress (psWallet sc) (recipientsOf sc)
                        got = either (const []) outputsOf r
                        raised =
                            or
                                [ out ^. coinTxOutL /= Coin (lovelaceIn asked)
                                | (out, (_, asked)) <- zip got (askedOf sc)
                                ]
                    in  cover 30 (isRight r) "paid"
                            $ cover 5 (isLeft r) "refused"
                            $ cover 8 raised "an output raised"
                            $ cover 8 (length got > length (psRecipients sc)) "with change"
                            $ cover
                                3
                                (isRight r && length got == length (psRecipients sc))
                                "without change"
                            $ property True

-- | A scenario's recipients as the library takes them.
recipientsOf :: PaymentScenario -> [Recipient]
recipientsOf sc =
    [ Recipient (recipientAddresses !! i) v
    | (i, v) <- psRecipients sc
    ]

-- | The recipients' addresses and what each asked for.
askedOf :: PaymentScenario -> [(Addr, MaryValue)]
askedOf sc = [(recipientAddresses !! i, v) | (i, v) <- psRecipients sc]

-- | Properties of a payment that was built, else vacuously true.
built :: PaymentScenario -> (Payment -> Property) -> Property
built sc k =
    case buildPayment testParams walletAddress (psWallet sc) (recipientsOf sc) of
        Right payment -> answers sc payment .&&. k payment
        Left _ -> property True

{- | A payment answers the request: one output for each recipient, in
order, at its address with the tokens asked and not less ada, then at
most one more; it spends only the wallet's outputs; its summary has a line
for each recipient with the address and the amount asked. A property
cannot pass over a payment that dropped or merged what it was given.
-}
answers :: PaymentScenario -> Payment -> Property
answers sc payment =
    counterexample
        (show (length (outputsOf payment), n))
        (length (outputsOf payment) `elem` [n, n + 1])
        .&&. pairUp
            (recipientOutputs sc payment)
            (askedOf sc)
            ( \rows ->
                conjoin
                    [ counterexample (show (out, addr, asked)) $
                        out ^. addrTxOutL === addr
                            .&&. tokensIn (out ^. valueTxOutL) === tokensIn asked
                            .&&. out ^. coinTxOutL >= Coin (lovelaceIn asked)
                    | (out, (addr, asked)) <- rows
                    ]
            )
        .&&. conjoin
            [ counterexample (show ref) (Map.member ref (psWallet sc))
            | ref <- Set.toList (paymentBody payment ^. inputsTxBodyL)
            ]
        .&&. map
            (\l -> (lineAddress l, lineRequested l))
            (summaryRecipients (paymentView payment))
            === askedOf sc
  where
    n = length (psRecipients sc)

-- | The outputs paying recipients, which come before any change.
recipientOutputs :: PaymentScenario -> Payment -> [TxOut ConwayEra]
recipientOutputs sc = take (length (psRecipients sc)) . outputsOf

-- | The lines of a summary that send to a recipient.
sendLines :: Payment -> ([Text] -> Property) -> Property
sendLines payment = ($ filter ("send " `T.isPrefixOf`) (paymentSummary payment))

-- | Pair two lists of the same length; a different length fails.
pairUp :: [a] -> [b] -> ([(a, b)] -> Property) -> Property
pairUp xs ys k
    | length xs == length ys = k (zip xs ys)
    | otherwise =
        counterexample
            ("lists of different length: " <> show (length xs, length ys))
            False

outputsOf :: Payment -> [TxOut ConwayEra]
outputsOf = toList . (^. outputsTxBodyL) . paymentBody

-- | What the body's inputs hold, read from the wallet.
spentOf :: PaymentScenario -> Payment -> MaryValue
spentOf sc payment =
    mconcat
        [ out ^. valueTxOutL
        | ref <- Set.toList (paymentBody payment ^. inputsTxBodyL)
        , let out =
                fromMaybe
                    (error "the body spends an output the wallet does not hold")
                    (Map.lookup ref (psWallet sc))
        ]

-- | An output one lovelace smaller than it is would fall under its minimum.
lessOne :: TxOut ConwayEra -> Bool
lessOne out =
    let smaller = out & coinTxOutL .~ (out ^. coinTxOutL <> Coin (-1))
    in  smaller ^. coinTxOutL < getMinCoinTxOut testParams smaller

tokensIn :: MaryValue -> Map (PolicyID, AssetName) Integer
tokensIn = tokenMap

minus
    :: Map (PolicyID, AssetName) Integer
    -> Map (PolicyID, AssetName) Integer
    -> Map (PolicyID, AssetName) Integer
minus a b = Map.filter (> 0) (Map.unionWith (+) a (Map.map negate b))

(<->) :: Coin -> Coin -> Coin
Coin a <-> Coin b = Coin (a - b)

-- | Ada as a person reads it: whole ada, a point, six places of lovelace.
renderAda :: Integer -> Text
renderAda l =
    T.pack (printf "%d.%06d ada" (l `div` 1_000_000) (l `mod` 1_000_000))

-- | A value as the summary prints it: the ada, then each token.
renderValue :: MaryValue -> Text
renderValue v =
    renderAda (lovelaceIn v)
        <> mconcat
            [ " + "
                <> T.pack (show q)
                <> " "
                <> policyHex policy
                <> "."
                <> nameHex name
            | ((policy, name), q) <- Map.toList (tokensIn v)
            ]

policyHex :: PolicyID -> Text
policyHex (PolicyID (ScriptHash h)) = hexTextOf (hashToBytes h)

nameHex :: AssetName -> Text
nameHex (AssetName bytes) = hexTextOf (SBS.fromShort bytes)

-- | An amount of lovelace of any width a coin is encoded in.
genCoin :: Gen Integer
genCoin = do
    width <- chooseInteger (0, 64)
    chooseInteger (0, 2 ^ width)

{- | The change of a payment with the ada given: the tokens the payment's
change carries, none when it has no change.
-}
changeValueOf :: Payment -> Integer -> Value (PolicyID, AssetName)
changeValueOf payment ada =
    valueFromParts
        ada
        (maybe Map.empty tokensIn (summaryChange (paymentView payment)))

-- | The draft a payment describes, with the fee and the change ada given.
draftOfPayment
    :: Payment
    -> Integer
    -> Integer
    -> Draft TxIn Addr (PolicyID, AssetName)
draftOfPayment payment fee change =
    Draft
        { draftInputs = Set.toList (paymentBody payment ^. inputsTxBodyL)
        , draftOutputs =
            [ (lineAddress l, valueFromParts (lovelaceIn v) (tokensIn v))
            | l <- summaryRecipients (paymentView payment)
            , let v = lineSent l
            ]
        , draftChange = Just (changeValueOf payment change)
        , draftFee = fee
        }
