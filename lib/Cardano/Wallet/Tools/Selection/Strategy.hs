{- |
Module      : Cardano.Wallet.Tools.Selection.Strategy
Description : Pure token-aware payment selection.
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

Selection of the inputs that fund a payment of ada and native tokens.
The pure core knows only an abstract 'Value' (an asset to a positive
quantity, ada being one asset) and is given the ledger's arithmetic as
functions: the minimum ada of an output, the minimum fee of a
transaction, the minimum ada of the change. The ledger instantiation
supplies the real ones.

'LargestFirst' is the default; 'RandomImprove' is a seeded, deterministic
ordering whose seed keeps it reproducible under GHC-WASM/GHC-JS where
ambient randomness is unavailable.
-}
module Cardano.Wallet.Tools.Selection.Strategy
    ( -- * Strategy
      Strategy (..)

      -- * Values
    , Asset (..)
    , Value
    , valueFromParts
    , lovelaceOf
    , tokensOf

      -- * Request
    , Candidate (..)
    , Recipient (..)
    , Draft (..)

      -- * Result
    , Output (..)
    , Selection (..)
    , Shortfall (..)

      -- * Selection
    , inputOrder
    , selectPayment
    ) where

import Control.Applicative ((<|>))
import Data.List (sort, sortBy, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust, listToMaybe)
import Data.Ord (Down (..), comparing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Word (Word64)

-- | How inputs are ordered before greedy accumulation.
data Strategy
    = -- | Largest lovelace first; fewest inputs.
      LargestFirst
    | -- | Seeded deterministic ordering (reproducible coin selection).
      RandomImprove !Word64
    deriving stock (Eq, Show)

-- | An asset: ada, or a token named by the ledger layer.
data Asset token = Ada | Token token
    deriving stock (Eq, Ord, Show)

{- | A quantity of each asset. Every quantity is positive: an asset
that is absent is zero.
-}
newtype Value token = Value (Map (Asset token) Integer)
    deriving stock (Eq, Show)

instance (Ord token) => Semigroup (Value token) where
    Value a <> Value b = Value (Map.unionWith (+) a b)

instance (Ord token) => Monoid (Value token) where
    mempty = Value Map.empty

{- | A value of the given lovelace and tokens. Quantities that are not
positive are dropped.
-}
valueFromParts
    :: (Ord token) => Integer -> Map token Integer -> Value token
valueFromParts ada tokens =
    Value . Map.filter (> 0) $
        Map.insert Ada ada (Map.mapKeysMonotonic Token tokens)

-- | The ada of a value.
lovelaceOf :: (Ord token) => Value token -> Integer
lovelaceOf (Value m) = Map.findWithDefault 0 Ada m

-- | The tokens of a value, without the ada.
tokensOf :: (Ord token) => Value token -> Map token Integer
tokensOf (Value m) =
    Map.fromList [(t, q) | (Token t, q) <- Map.toList m]

{- | A wallet output offered as a funding input, under an opaque
reference (a @TxIn@ in the ledger layer). References are distinct.
-}
data Candidate ref token = Candidate
    { candidateRef :: !ref
    , candidateValue :: !(Value token)
    }
    deriving stock (Eq, Show)

-- | What a recipient asks to receive, at an address.
data Recipient addr token = Recipient
    { recipientAddress :: !addr
    , recipientValue :: !(Value token)
    }
    deriving stock (Eq, Show)

{- | A transaction as the fee function sees it: the inputs spent, the
recipient outputs and the change as they would be sent, and the fee the
transaction would declare.
-}
data Draft ref addr token = Draft
    { draftInputs :: [ref]
    , draftOutputs :: [(addr, Value token)]
    , draftChange :: Maybe (Value token)
    , draftFee :: !Integer
    }
    deriving stock (Eq, Show)

-- | A recipient output as sent, next to what was requested.
data Output addr token = Output
    { outputAddress :: !addr
    , outputRequested :: !(Value token)
    , outputSent :: !(Value token)
    }
    deriving stock (Eq, Show)

-- | The result of a selection.
data Selection ref addr token = Selection
    { selectedInputs :: [Candidate ref token]
    , selectedOutputs :: [Output addr token]
    , selectedChange :: Maybe (Value token)
    , selectedFee :: !Integer
    , selectedFeeDust :: !Integer
    -- ^ Leftover ada added to the fee because it could not be change.
    }
    deriving stock (Eq, Show)

-- | Why a selection failed: what is missing, by asset.
data Shortfall token = Shortfall
    { shortfallAda :: !Integer
    -- ^ Ada missing, zero when the ada suffices.
    , shortfallAdded :: !Integer
    -- ^ The part of 'shortfallAda' that raised minimums and the fee
    -- added to what was asked.
    , shortfallTokens :: Map token Integer
    -- ^ Tokens the wallet holds, but too little of.
    , shortfallUnknown :: Set token
    -- ^ Tokens the wallet holds none of.
    }
    deriving stock (Eq, Show)

{- | The order in which inputs are tried: for each requested token, in
token order, the inputs holding it in the strategy's order until the
requested amount is held, then every other input in the strategy's order.
The listing order of the candidates never matters: they are put in order
of reference first.
-}
inputOrder
    :: (Ord ref, Ord token)
    => Strategy
    -> Map token Integer
    -> [Candidate ref token]
    -> [Candidate ref token]
inputOrder strategy requested candidates = chosen ++ rest
  where
    (chosen, rest) = tokenCover strategy requested candidates

-- | The inputs that cover the requested tokens, and the others after them.
tokenCover
    :: (Ord ref, Ord token)
    => Strategy
    -> Map token Integer
    -> [Candidate ref token]
    -> ([Candidate ref token], [Candidate ref token])
tokenCover strategy requested candidates =
    foldl cover ([], orderBy strategy candidates) (Map.toList requested)
  where
    cover (chosen, rest) (t, asked)
        | sum (map (amountOf t) chosen) >= asked = (chosen, rest)
        | otherwise = case break ((> 0) . amountOf t) rest of
            (before, c : after) -> cover (chosen ++ [c], before ++ after) (t, asked)
            (_, []) -> (chosen, rest)
    amountOf t = Map.findWithDefault 0 t . tokensOf . candidateValue

{- | Select the inputs that fund a payment.

Arguments: the strategy, the minimum ada of an output at an address
carrying a value, the minimum fee of a draft, the minimum ada of the
change carrying a value, the recipients, the wallet's candidates.

Every recipient output is raised to its minimum ada. The inputs are the
smallest prefix of 'inputOrder', holding the requested tokens, that can
pay. A prefix can pay in one of two ways, the first preferred:

* with a change: the fee is the least fee that covers the minimum fee of
  the draft that declares it and has the change, and the change, which
  holds every leftover token and the ada left after the fee, reaches its
  own minimum. A prefix that has such a fee pays with a change, whatever
  the other fees do;
* without a change, when no token is left over and no fee gives a change
  that stands: the ada left covers the fee of the draft without a change.
  What is left joins the fee and is reported as dust.

The fee returned covers the minimum fee of the draft returned, whose
inputs are listed in the order of their references.

What the supplied functions must satisfy. The minimum ada of an output and
the minimum ada of a change do not decrease as the ada they are given
grows, and a change that reaches its minimum still reaches it as it holds
more ada. The minimum fee of a draft is deterministic, does not decrease
as the fee the draft declares grows or as the ada of its change grows, and
has an upper bound over the drafts of one set of inputs and outputs. The
fee may fall as a larger fee shrinks the change, so the fees that cover
their own quote need not be consecutive; the least is found from a floor,
the least fee that covers the quote with the smallest change that can
stand, to a roof, the least fee that covers the quote with the largest
change that is possible, which itself covers its quote. A function outside
these properties is outside the contract.

A shortfall names the least extra ada that lets some prefix pay, found by
doubling and halving the extra ada, which assumes that more ada never makes
a prefix unable to pay; with the tokens the wallet lacks made good.
-}
selectPayment
    :: (Ord ref, Ord token)
    => Strategy
    -> (addr -> Value token -> Integer)
    -> (Draft ref addr token -> Integer)
    -> (Value token -> Integer)
    -> [Recipient addr token]
    -> [Candidate ref token]
    -> Either (Shortfall token) (Selection ref addr token)
selectPayment strategy outputMinimum feeFor changeMinimum recipients candidates
    | not (Map.null missing && Set.null unknown) = Left shortfall
    | otherwise = maybe (Left shortfall) Right pick
  where
    outputs =
        [ Output addr requested (raise addr requested)
        | Recipient addr requested <- recipients
        ]

    raise addr v
        | lovelaceOf v >= least = v
        | otherwise = raise addr (valueFromParts least (tokensOf v))
      where
        least = outputMinimum addr v

    requestedAda = sum (map (lovelaceOf . recipientValue) recipients)
    requestedTokens =
        Map.unionsWith (+) (map (tokensOf . recipientValue) recipients)
    sentAda = sum (map (lovelaceOf . outputSent) outputs)

    heldTokens = Map.unionsWith (+) (map (tokensOf . candidateValue) candidates)
    missing =
        Map.mapMaybeWithKey
            ( \t asked ->
                let held = Map.findWithDefault 0 t heldTokens
                in  if held > 0 && held < asked
                        then Just (asked - held)
                        else Nothing
            )
            requestedTokens
    unknown =
        Map.keysSet
            ( Map.filterWithKey (\t _ -> Map.notMember t heldTokens) requestedTokens
            )

    (covering, others) = tokenCover strategy requestedTokens candidates
    order = covering ++ others

    -- Every prefix of the order that holds the requested tokens, shortest
    -- first; the empty prefix only for an empty wallet.
    states =
        [ take k order
        | k <- [max (min 1 (length order)) (length covering) .. length order]
        ]

    -- The smallest prefix that can pay, with a change when it can.
    pick = listToMaybe (catMaybes [changeAt st <|> dustAt st | st <- states])

    changeAt st = build st <$> fst (options st)
    dustAt st = build st <$> snd (options st)

    options chosen =
        settle
            (sort (map candidateRef chosen))
            (sum (map (lovelaceOf . candidateValue) chosen))
            (Map.unionsWith (+) (map (tokensOf . candidateValue) chosen))

    build chosen (change, fee, dust) =
        Selection
            { selectedInputs = sortOn candidateRef chosen
            , selectedOutputs = outputs
            , selectedChange = change
            , selectedFee = fee
            , selectedFeeDust = dust
            }

    -- The way of spending inputs of the given ada and tokens with a
    -- change, and the way with the leftover ada as fee when no token is
    -- left over, each when valid. The inputs are priced in the order the
    -- result lists them.
    settle refs ada tokens = (withChange, withoutChange)
      where
        leftover = Map.filter (> 0) (Map.unionWith (-) tokens requestedTokens)
        spare = ada - sentAda
        draft change fee =
            Draft
                { draftInputs = refs
                , draftOutputs = [(outputAddress o, outputSent o) | o <- outputs]
                , draftChange = change
                , draftFee = fee
                }
        withChange =
            let kept fee = valueFromParts (spare - fee) leftover
                quote change fee =
                    feeFor
                        (draft (Just (valueFromParts change leftover)) fee)
                stands fee =
                    spare - fee >= 0
                        && spare - fee >= changeMinimum (kept fee)
                covers fee = quote (spare - fee) fee <= fee
                -- No change stands with less ada than this, and none can
                -- hold more than the spare: the fee that covers the quote
                -- at the first change is a floor under every fee that
                -- covers its own quote, the one at the second covers its
                -- own quote.
                floorFee = climb (quote (changeMinimum (valueFromParts 0 leftover))) 0
                roofFee = climb (quote spare) floorFee
            in  listToMaybe
                    ( [ (Just (kept fee), fee, 0 :: Integer)
                      | fee <- takeWhile stands [floorFee .. roofFee]
                      , covers fee
                      ]
                    )
        withoutChange =
            let least = feeFor (draft Nothing spare)
            in  if Map.null leftover && spare >= least
                    then Just (Nothing, spare, spare - least)
                    else Nothing

    -- The ada missing for the best prefix: the least extra ada with which
    -- some prefix can pay, the tokens the wallet lacks made good.
    shortfall =
        Shortfall
            { shortfallAda = missingAda
            , shortfallAdded = missingAda - max 0 (requestedAda - bestAda)
            , shortfallTokens = missing
            , shortfallUnknown = unknown
            }
    (missingAda, bestAda) =
        foldr1
            (\a b -> if fst a <= fst b then a else b)
            [ (leastExtra st, sum (map (lovelaceOf . candidateValue) st))
            | st <- states
            ]
    leastExtra st
        | possible st 0 = 0
        | otherwise = smallest 1 (until (possible st) (* 2) 1)
      where
        smallest low high
            | low >= high = high
            | possible st mid = smallest low mid
            | otherwise = smallest (mid + 1) high
          where
            mid = (low + high) `div` 2
    possible st extra =
        let (kept, spent) =
                settle
                    (sort (map candidateRef st))
                    (sum (map (lovelaceOf . candidateValue) st) + extra)
                    ( Map.unionWith
                        max
                        (Map.unionsWith (+) (map (tokensOf . candidateValue) st))
                        requestedTokens
                    )
        in  isJust kept || isJust spent

{- | The least fee, from the one given up, that covers its quote: while the
quote is above the fee, the fee becomes the quote.
-}
climb :: (Integer -> Integer) -> Integer -> Integer
climb quote fee
    | quote fee <= fee = fee
    | otherwise = climb quote (quote fee)

{- | Candidates in the order a strategy takes them; ties and the seeded
order both start from the order of references.
-}
orderBy
    :: (Ord ref, Ord token)
    => Strategy
    -> [Candidate ref token]
    -> [Candidate ref token]
orderBy strategy candidates = case strategy of
    LargestFirst ->
        sortBy
            ( comparing (Down . lovelaceOfCandidate)
                <> comparing candidateRef
            )
            candidates
    RandomImprove seed ->
        map snd
            . sortBy (comparing fst)
            . zip (lcgStream seed)
            $ sortOn candidateRef candidates
  where
    lovelaceOfCandidate = lovelaceOf . candidateValue

{- | A deterministic pseudo-random key stream from a 64-bit seed
(Knuth's MMIX LCG constants). Pure and portable: no system RNG.
-}
lcgStream :: Word64 -> [Word64]
lcgStream = iterate step
  where
    step s = s * 6364136223846793005 + 1442695040888963407
