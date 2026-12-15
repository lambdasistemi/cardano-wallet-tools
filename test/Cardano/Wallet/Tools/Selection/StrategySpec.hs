{- |
Module      : Cardano.Wallet.Tools.Selection.StrategySpec
Description : Tests for token-aware payment selection.
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

Every property reads what it compares against from the generated wallet
and recipients and from the arithmetic of "Support.Selection", never
from a second selection. The examples carry numbers worked out by hand
from the flat arithmetic written beside them.
-}
module Cardano.Wallet.Tools.Selection.StrategySpec
    ( spec
    ) where

import Cardano.Wallet.Tools.Selection.Strategy
import Data.Either (isLeft, isRight)
import Data.List (nub, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set qualified as Set
import Support.Selection
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = describe "selectPayment" $ do
    describe "covers every asset" $ do
        it "holds at least the requested tokens, and the ada and the fee" $
            forAll genScenario $ \sc ->
                paid sc $ \sel ->
                    let held = heldBy sc sel
                        asked = requestedTotal (scRecipients sc)
                    in  counterexample (show sel) $
                            tokensOf held `covers` tokensOf asked
                                .&&. lovelaceOf held
                                    >= lovelaceOf asked + selectedFee sel
        it
            "answers the request: the wallet's own outputs once each, every recipient once in order"
            $ forAll genScenario
            $ \sc ->
                paid sc (const (property True))

    describe "inputs holding requested tokens are chosen" $ do
        it "picks the input with the token though it holds one lovelace" $
            forAll genScenario $ \sc ->
                let holder = Candidate 100 (val 1 [(9, 3)])
                    rich = Candidate 101 (val 1000 [])
                    asked =
                        case map plain (scRecipients sc) of
                            (r : rs) ->
                                r{recipientValue = recipientValue r <> val 0 [(9, 2)]}
                                    : rs
                            [] -> []
                    wallet = holder : rich : scWallet sc
                in  case run (scStrategy sc) asked wallet of
                        Right sel ->
                            counterexample (show sel) $
                                100 `elem` map candidateRef (selectedInputs sel)
                                    .&&. fmap (Map.lookup 9 . tokensOf) (selectedChange sel)
                                        === Just (Just 1)
                        Left s -> counterexample (show s) False
        it "needs the token holder although a larger input pays the ada" $ do
            let holder = Candidate 1 (val 5 [(7, 4)])
                big = Candidate 0 (val 500 [])
                asked = [Recipient 0 (val 20 [(7, 4)])]
            fmap
                (map candidateRef . selectedInputs)
                (run LargestFirst asked [big, holder])
                `shouldBe` Right [0, 1]

    describe "raises every output to the ledger minimum" $ do
        it "gives each output its minimum ada and the tokens asked" $
            forAll genScenario $ \sc ->
                paid sc $ \sel ->
                    conjoin
                        [ counterexample (show o) $
                            lovelaceOf (outputSent o)
                                >= outputMinimumOf (outputAddress o) (outputSent o)
                                .&&. lovelaceOf (outputSent o)
                                    >= lovelaceOf (outputRequested o)
                                .&&. tokensOf (outputSent o)
                                    === tokensOf (outputRequested o)
                        | o <- selectedOutputs sel
                        ]
        it "raises no further than the minimum, and leaves a large ask alone" $
            forAll genScenario $ \sc ->
                paid sc $ \sel ->
                    conjoin
                        [ counterexample (show o) $
                            outputSent o == outputRequested o
                                .||. lovelaceOf (outputSent o) - 1
                                    < outputMinimumOf
                                        (outputAddress o)
                                        (lowered (outputSent o))
                        | o <- selectedOutputs sel
                        ]
        it "reports the requested ada next to the raised one" $ do
            let asked = [Recipient 0 (val 5 [])]
                wallet = [Candidate 0 (val 100 [])]
            fmap selectedOutputs (runFlat asked wallet)
                `shouldBe` Right [Output 0 (val 5 []) (val 10 [])]

    describe "gives change its minimum" $ do
        it "carries every leftover token, however small the ada" $
            forAll genScenario $ \sc ->
                paid sc $ \sel ->
                    let held = heldBy sc sel
                        asked = requestedTotal (scRecipients sc)
                        leftover =
                            Map.filter (> 0) (Map.unionWith (-) (tokensOf held) (tokensOf asked))
                    in  counterexample (show sel) $
                            maybe Map.empty tokensOf (selectedChange sel)
                                === leftover
        it "holds at least its own minimum ada" $
            forAll genScenario $ \sc ->
                paid sc $ \sel ->
                    case selectedChange sel of
                        Just c ->
                            counterexample (show c) $
                                lovelaceOf c >= changeMinimumOf c
                        Nothing -> property True
        it
            "pays with the smallest prefix of the input order that can, with a change when it can"
            $ forAll genScenario
            $ \sc ->
                let result = run (scStrategy sc) (scRecipients sc) (scWallet sc)
                    expected = smallestPrefix sc
                in  counterexample (show (result, fmap (map candidateRef . fst) expected)) $
                        fmap
                            (sort . map candidateRef . selectedInputs)
                            (either (const Nothing) Just result)
                            === fmap (sort . map candidateRef . fst) expected
                            .&&. fmap (isJust . selectedChange) (either (const Nothing) Just result)
                                === fmap
                                    ((\case WithChange _ -> True; WithDust -> False) . snd)
                                    expected
        it
            "closes the fee on the draft that has the change, and reports the rest as dust"
            $ forAll genScenario
            $ \sc ->
                paid sc $ \sel ->
                    let held = heldBy sc sel
                        spare =
                            lovelaceOf held
                                - sum (map (lovelaceOf . expectedSent) (scRecipients sc))
                        leftover =
                            Map.filter
                                (> 0)
                                ( Map.unionWith
                                    (-)
                                    (tokensOf held)
                                    (tokensOf (requestedTotal (scRecipients sc)))
                                )
                        quote =
                            feeOf
                                . changeDraft
                                    (map candidateRef (selectedInputs sel))
                                    (scRecipients sc)
                                    spare
                                    leftover
                        stands f =
                            changeMinimumOf (valueFromParts (spare - f) leftover)
                                <= spare - f
                    in  counterexample (show (sel, spare)) $
                            case selectedChange sel of
                                Just _ ->
                                    selectedFeeDust sel === 0
                                        .&&. Just (selectedFee sel)
                                            === leastCoveringFee
                                                quote
                                                [f | f <- [0 .. spare], stands f]
                                Nothing ->
                                    selectedFeeDust sel >= 0
                                        .&&. selectedFee sel - feeOf (draftOf sel)
                                            === selectedFeeDust sel
        it
            "pays exactly when the first input does, whatever else the wallet holds"
            $ do
                let asked = [Recipient 0 (val 10 [])]
                    other = Candidate 1 (val 5 [(1, 1)])
                    shape w =
                        fmap
                            ( \s ->
                                ( map candidateRef (selectedInputs s)
                                , selectedChange s
                                , selectedFee s
                                , selectedFeeDust s
                                )
                            )
                            (runFlat asked w)
                shape [Candidate 0 (val 13 []), other]
                    `shouldBe` Right ([0], Nothing, 3, 0)
                shape [Candidate 0 (val 14 []), other]
                    `shouldBe` Right ([0], Nothing, 4, 1)
        it
            "ignores an unrelated token output of little ada at the end of the order"
            $ forAll genScenario
            $ \sc ->
                let extra = Candidate 100 (val 1 [(9, 3)])
                    alone = run LargestFirst (scRecipients sc) (scWallet sc)
                in  case alone of
                        Right _ ->
                            run LargestFirst (scRecipients sc) (extra : scWallet sc) === alone
                        Left _ -> property True
        it
            "takes the least fee that stands when the quote falls as change shrinks"
            $ do
                let quote d = case draftChange d of
                        Just c
                            | lovelaceOf c >= 20 || draftFee d >= 4 -> 10
                        _ -> 3
                    sel =
                        must
                            ( selectPayment
                                LargestFirst
                                (\_ _ -> 10)
                                quote
                                (const 12)
                                [Recipient 0 (val 10 [])]
                                [Candidate 0 (val 30 [])]
                                :: Either (Shortfall Int) Sel
                            )
                (selectedChange sel, selectedFee sel)
                    `shouldBe` (Just (val 17 []), 3)
        it
            "gives a change at the least fee that covers its own quote whenever one stands, for any fee function of the contract"
            $ checkCoverage
            $ forAll genClosing
            $ \cl ->
                let quote = shapeQuote (clFee cl)
                    result =
                        selectPayment
                            LargestFirst
                            outputMinimumOf
                            quote
                            (shapeChangeMinimum (clChange cl))
                            [closingRecipient cl]
                            [closingCandidate cl]
                    spare = closingSpare cl
                    outputs =
                        [ Output
                            0
                            (recipientValue (closingRecipient cl))
                            (expectedSent (closingRecipient cl))
                        ]
                    selection change fee dust =
                        Selection
                            { selectedInputs = [closingCandidate cl]
                            , selectedOutputs = outputs
                            , selectedChange = change
                            , selectedFee = fee
                            , selectedFeeDust = dust
                            }
                    fromZero =
                        settledFee
                            ( quote
                                . changeDraft [0] [closingRecipient cl] spare (closingLeftover cl)
                            )
                    expected = case (closingLeast cl, closingDust cl) of
                        (Just fee, _) ->
                            Right
                                ( selection
                                    (Just (valueFromParts (spare - fee) (closingLeftover cl)))
                                    fee
                                    0
                                )
                        (Nothing, Just dust) -> Right (selection Nothing spare dust)
                        (Nothing, Nothing) -> Left ()
                in  cover
                        5
                        (isJust (closingLeast cl) && closingLeast cl /= Just fromZero)
                        "a change at a fee below the first fixed point"
                        . cover
                            5
                            (isNothing (closingLeast cl) && isJust (closingDust cl))
                            "dust, no change stands"
                        . cover
                            10
                            (isNothing (closingLeast cl) && isNothing (closingDust cl))
                            "short"
                        . counterexample (show (result, closingLeast cl, closingDust cl))
                        $ either (const (Left ())) Right result === expected
                            .&&. either
                                (const (property True))
                                ( \sel ->
                                    property (selectedFee sel >= quote (draftOf sel))
                                )
                                result
        it "keeps a valid change rather than paying it as fee" $ do
            let asked = [Recipient 0 (val 20 [])]
                wallet = [Candidate 0 (val 100 [])]
                sel = must (runFlat asked wallet)
            (selectedChange sel, selectedFee sel, selectedFeeDust sel)
                `shouldBe` (Just (val 77 []), 3, 0)
        it "turns dust into fee when no input is left" $ do
            let asked = [Recipient 0 (val 10 [])]
                wallet = [Candidate 0 (val 14 [])]
                sel = must (runFlat asked wallet)
            (selectedChange sel, selectedFee sel, selectedFeeDust sel)
                `shouldBe` (Nothing, 4, 1)
        it
            "takes the first input alone when it can pay, though a change would need another"
            $ do
                let asked = [Recipient 0 (val 10 [(1, 1)])]
                    wallet =
                        [ Candidate 0 (val 14 [(1, 1)])
                        , Candidate 1 (val 20 [])
                        ]
                    sel = must (runFlat asked wallet)
                ( map candidateRef (selectedInputs sel)
                    , selectedChange sel
                    , selectedFee sel
                    )
                    `shouldBe` ([0], Nothing, 4)

    describe "conserves value" $
        it "spends exactly what it sends, keeps and pays, asset by asset" $
            forAll genScenario $ \sc ->
                paid sc $ \sel ->
                    let held = heldBy sc sel
                        sent = mconcat (map outputSent (selectedOutputs sel))
                        change = fromMaybe mempty (selectedChange sel)
                        fee = val (selectedFee sel) []
                    in  counterexample (show sel) $
                            held === sent <> change <> fee

    describe "pays the fee of the transaction it builds" $
        it "declares at least the minimum fee of the draft it returns" $
            forAll genScenario $ \sc ->
                paid sc $ \sel ->
                    counterexample (show (draftOf sel)) $
                        selectedFee sel >= feeOf (draftOf sel)

    describe "names the shortfall" $ do
        it "lists the unknown and the insufficient tokens apart" $
            forAll genScenario $ \sc ->
                case run (scStrategy sc) (scRecipients sc) (scWallet sc) of
                    Left s ->
                        let (missing, unknown) = tokenGaps sc
                        in  counterexample (show s) $
                                shortfallTokens s === missing
                                    .&&. shortfallUnknown s === unknown
                                    .&&. Set.null
                                        ( Set.intersection
                                            (Map.keysSet (shortfallTokens s))
                                            (shortfallUnknown s)
                                        )
                                    .&&. shortfallAdded s >= 0
                                    .&&. shortfallAdded s <= shortfallAda s
                    Right _ -> property True
        it "is never an empty shortfall" $
            forAll genScenario $ \sc ->
                case run (scStrategy sc) (scRecipients sc) (scWallet sc) of
                    Left s ->
                        counterexample (show s) $
                            shortfallAda s > 0
                                || not (Map.null (shortfallTokens s))
                                || not (Set.null (shortfallUnknown s))
                    Right _ -> property True
        it
            "is the least extra ada that lets the best prefix pay, worked out again by trial"
            $ forAll genScenario
            $ \sc ->
                case run (scStrategy sc) (scRecipients sc) (scWallet sc) of
                    Left s ->
                        let (extra, held) = leastExtraAda sc
                        in  counterexample (show (s, extra, held)) $
                                shortfallAda s === extra
                                    .&&. shortfallAdded s
                                        === extra - max 0 (lovelaceOf (requestedTotal (scRecipients sc)) - held)
                    Right _ -> property True
        it
            "separates a token the wallet holds none of from one it holds too little of"
            $ do
                let asked = [Recipient 0 (val 10 [(1, 5), (2, 1)])]
                    wallet = [Candidate 0 (val 100 [(1, 2)])]
                runFlat asked wallet
                    `shouldBe` Left
                        Shortfall
                            { shortfallAda = 0
                            , shortfallAdded = 0
                            , shortfallTokens = Map.fromList [(1, 3)]
                            , shortfallUnknown = Set.fromList [2]
                            }
        it
            "counts what the minimum and the fee added to a request the wallet could meet"
            $ do
                let asked = [Recipient 0 (val 5 [])]
                    wallet = [Candidate 0 (val 11 [])]
                fmap
                    (\s -> (shortfallAda s, shortfallAdded s))
                    (either Just (const Nothing) (runFlat asked wallet))
                    `shouldBe` Just (2, 2)
        it
            "counts the part of the request the wallet cannot meet apart from the additions"
            $ do
                let asked = [Recipient 0 (val 20 [])]
                    wallet = [Candidate 0 (val 8 [])]
                fmap
                    (\s -> (shortfallAda s, shortfallAdded s))
                    (either Just (const Nothing) (runFlat asked wallet))
                    `shouldBe` Just (15, 3)
        it "asks an empty wallet for the output and the fee" $ do
            let asked = [Recipient 0 (val 10 [])]
            fmap
                (\s -> (shortfallAda s, shortfallAdded s))
                (either Just (const Nothing) (runFlat asked []))
                `shouldBe` Just (13, 3)

    describe "is deterministic" $ do
        it "gives the same selection whatever order the wallet is listed in" $
            forAll genScenario $ \sc ->
                forAll (shuffle (scWallet sc)) $ \wallet ->
                    run (scStrategy sc) (scRecipients sc) wallet
                        === run (scStrategy sc) (scRecipients sc) (scWallet sc)
        it "breaks a tie of equal inputs by reference, not by position" $ do
            let asked = [Recipient 0 (val 20 [])]
                tie = [Candidate r (val 50 []) | r <- [3, 1, 2]]
            fmap (map candidateRef . selectedInputs) (runFlat asked tie)
                `shouldBe` Right [1]

    describe "orders by strategy" $
        it "spends the fewest inputs under LargestFirst" $ do
            let asked = [Recipient 0 (val 20 [])]
                wallet =
                    [ Candidate 0 (val 15 [])
                    , Candidate 1 (val 40 [])
                    , Candidate 2 (val 15 [])
                    ]
            fmap (map candidateRef . selectedInputs) (runFlat asked wallet)
                `shouldBe` Right [1]

    describe "the generated scenarios" $
        it "reach every outcome the properties reason about" $
            checkCoverage $
                forAll genScenario $ \sc ->
                    let r = run (scStrategy sc) (scRecipients sc) (scWallet sc)
                    in  cover 30 (isRight r) "paid"
                            $ cover 8 (isLeft r) "short"
                            $ cover 8 (either (const False) raisedOutput r) "an output raised"
                            $ cover 4 (either (const False) dusty r) "dust added to the fee"
                            $ cover 8 (either (const False) tokenChange r) "token change"
                            $ cover
                                8
                                (either (const False) ((> 1) . length . selectedInputs) r)
                                "several inputs"
                            $ property True

{- | Properties of a payment that was found, else vacuously true. Every
property first requires the result to answer the request: one output for
each recipient, in order, at its address, asking what was asked and sent
as the minimum implies; inputs that are the wallet's own entries, once
each. A property cannot pass over a result that dropped, merged or
rewrote what it was given.
-}
paid :: Scenario -> (Sel -> Property) -> Property
paid sc k = case run (scStrategy sc) (scRecipients sc) (scWallet sc) of
    Right sel -> answers sc sel .&&. k sel
    Left _ -> property True

answers :: Scenario -> Sel -> Property
answers sc sel =
    counterexample (show sel) $
        [ (outputAddress o, outputRequested o, outputSent o)
        | o <- selectedOutputs sel
        ]
            === [ (recipientAddress r, recipientValue r, expectedSent r)
                | r <- scRecipients sc
                ]
            .&&. conjoin
                [ counterexample (show c) (c `elem` scWallet sc)
                | c <- selectedInputs sel
                ]
            .&&. nub refs === refs
  where
    refs = map candidateRef (selectedInputs sel)

-- | @a@ holds at least as much of every token as @b@ asks.
covers :: Map Int Integer -> Map Int Integer -> Property
covers held asked =
    conjoin
        [ counterexample ("token " <> show t) $
            Map.findWithDefault 0 t held >= q
        | (t, q) <- Map.toList asked
        ]

-- | The tokens the wallet holds too little of, and those it holds none of.
tokenGaps :: Scenario -> (Map Int Integer, Set.Set Int)
tokenGaps sc =
    ( Map.fromList
        [ (t, q - h)
        | (t, q) <- Map.toList asked
        , let h = Map.findWithDefault 0 t held
        , h > 0
        , h < q
        ]
    , Set.fromList
        [ t
        | t <- Map.keys asked
        , Map.findWithDefault 0 t held == 0
        ]
    )
  where
    held = tokensOf (walletTotal (scWallet sc))
    asked = tokensOf (requestedTotal (scRecipients sc))

plain :: Recip -> Recip
plain r = r{recipientValue = val (lovelaceOf (recipientValue r)) []}

lowered :: V -> V
lowered v = val (lovelaceOf v - 1) (Map.toList (tokensOf v))

raisedOutput :: Sel -> Bool
raisedOutput = any (\o -> outputSent o /= outputRequested o) . selectedOutputs

dusty :: Sel -> Bool
dusty sel = selectedFeeDust sel > 0

tokenChange :: Sel -> Bool
tokenChange = maybe False (not . Map.null . tokensOf) . selectedChange

{- | Flat arithmetic for the worked examples: every output needs 10, a
transaction costs 3, change needs 12.
-}
runFlat
    :: [Recip]
    -> [Cand]
    -> Either (Shortfall Int) Sel
runFlat =
    selectPayment
        LargestFirst
        (\_ _ -> 10)
        (const 3)
        (const 12)

must :: (Show e) => Either e a -> a
must = either (error . show) id
