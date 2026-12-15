{- |
Module      : Support.Selection
Description : Generators and arithmetic for the selection specs
License     : Apache-2.0

The pure selection is given its arithmetic as functions. Here they are
small and value-dependent in the way the ledger's are: an output's
minimum grows with its tokens and with its own ada, a fee grows with
inputs, outputs, tokens, the change and the fee it declares. A property
compares a result against these functions and against the wallet and the
recipients that were generated, never against a second selection.
-}
module Support.Selection
    ( -- * Types of the specs
      Cand
    , Recip
    , Sel
    , V

      -- * Arithmetic
    , outputMinimumOf
    , changeMinimumOf
    , feeOf
    , run

      -- * Values
    , val
    , walletTotal
    , requestedTotal
    , draftOf
    , heldBy

      -- * Independent oracles
    , expectedSent
    , settledFee
    , leastCoveringFee
    , changeDraft
    , Way (..)
    , canPay
    , orderOf
    , prefixesOf
    , smallestPrefix
    , leastExtraAda

      -- * Fee functions inside the contract
    , FeeShape (..)
    , shapeQuote
    , ChangeShape (..)
    , shapeChangeMinimum
    , Closing (..)
    , genClosing
    , closingCandidate
    , closingRecipient
    , closingSpare
    , closingLeftover
    , closingLeast
    , closingDust

      -- * Scenarios
    , Scenario (..)
    , genScenario
    ) where

import Cardano.Wallet.Tools.Selection.Strategy
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Test.QuickCheck
    ( Gen
    , chooseInteger
    , elements
    , frequency
    , oneof
    , shuffle
    , vectorOf
    )

type V = Value Int
type Cand = Candidate Int Int
type Recip = Recipient Int Int
type Sel = Selection Int Int Int

-- | A value of the given ada and tokens.
val :: Integer -> [(Int, Integer)] -> V
val ada tokens = valueFromParts ada (Map.fromList tokens)

-- | The minimum ada of an output at address @a@ carrying @v@.
outputMinimumOf :: Int -> V -> Integer
outputMinimumOf a v =
    10
        + 3 * entries v
        + toInteger a
        + lovelaceOf v `div` 20

-- | The minimum ada of the change carrying @v@.
changeMinimumOf :: V -> Integer
changeMinimumOf v = 12 + 3 * entries v + lovelaceOf v `div` 20

-- | The minimum fee of a draft.
feeOf :: Draft Int Int Int -> Integer
feeOf d =
    2
        + 3 * toInteger (length (draftInputs d))
        + 2
            * toInteger
                (length (draftOutputs d) + maybe 0 (const 1) (draftChange d))
        + sum (map (entries . snd) (draftOutputs d))
        + maybe 0 entries (draftChange d)
        + maybe 0 ((`div` 50) . lovelaceOf) (draftChange d)
        + draftFee d `div` 30
        + (if draftInputs d == sort (draftInputs d) then 5 else 0)

entries :: V -> Integer
entries = toInteger . Map.size . tokensOf

-- | The selection with the arithmetic of this module.
run
    :: Strategy
    -> [Recip]
    -> [Cand]
    -> Either (Shortfall Int) Sel
run strategy =
    selectPayment strategy outputMinimumOf feeOf changeMinimumOf

-- | Everything the wallet holds.
walletTotal :: [Cand] -> V
walletTotal = mconcat . map candidateValue

-- | Everything the recipients asked for.
requestedTotal :: [Recip] -> V
requestedTotal = mconcat . map recipientValue

-- | The transaction a result describes, as the fee function sees it.
draftOf :: Sel -> Draft Int Int Int
draftOf sel =
    Draft
        { draftInputs = map candidateRef (selectedInputs sel)
        , draftOutputs =
            [(outputAddress o, outputSent o) | o <- selectedOutputs sel]
        , draftChange = selectedChange sel
        , draftFee = selectedFee sel
        }

-- | A strategy, a wallet and what is asked of it.
data Scenario = Scenario
    { scStrategy :: Strategy
    , scWallet :: [Cand]
    , scRecipients :: [Recip]
    }
    deriving stock (Show)

genStrategy :: Gen Strategy
genStrategy =
    oneof
        [ pure LargestFirst
        , RandomImprove . fromInteger <$> chooseInteger (0, 1000)
        ]

genTokens :: Integer -> Gen (Map Int Integer)
genTokens top = do
    n <- elements [0, 0, 1, 1, 2]
    pairs <-
        vectorOf n $ (,) <$> elements [0 .. 3] <*> chooseInteger (1, top)
    pure (Map.fromList pairs)

{- | A wallet of distinct references in any order, every input holding
at least @least@ ada.
-}
genWallet :: Integer -> Gen [Cand]
genWallet least = do
    n <- elements [0 .. 7]
    cands <- mapM candidate [0 .. n - 1]
    shuffle cands
  where
    candidate ref = do
        ada <-
            frequency
                [ (3, chooseInteger (least, 25))
                , (3, chooseInteger (max least 25, 120))
                ]
        tokens <- genTokens 5
        pure (Candidate ref (valueFromParts ada tokens))

{- | One to three recipients; most of the tokens asked are ones the
wallet holds, some in quantities it cannot meet, some it does not hold.
-}
genRecipientsFor :: [Cand] -> Gen [Recip]
genRecipientsFor wallet = do
    n <- elements [1, 1, 2, 3]
    vectorOf n $ do
        addr <- elements [0, 1, 2]
        ada <-
            frequency [(2, chooseInteger (0, 9)), (3, chooseInteger (10, 40))]
        asked <- do
            k <- elements [0, 0, 1, 1, 2]
            vectorOf k (frequency [(4, fromHeld), (1, anyToken)])
        pure (Recipient addr (valueFromParts ada (Map.fromList asked)))
  where
    held = Map.toList (tokensOf (walletTotal wallet))
    anyToken = (,) <$> elements [0 .. 3] <*> chooseInteger (1, 4)
    fromHeld
        | null held = anyToken
        | otherwise = do
            (t, q) <- elements held
            (,) t <$> chooseInteger (1, q)

{- | A plain wallet and one recipient who asks for all but a few units
of it: what is left over is dust, or too little to pay the fee.
-}
genTight :: Gen ([Cand], [Recip])
genTight = do
    n <- elements [1, 2, 3]
    cands <-
        mapM
            ( \ref ->
                Candidate ref . (`valueFromParts` Map.empty)
                    <$> chooseInteger (10, 60)
            )
            [0 .. n - 1]
    slack <- chooseInteger (0, 22)
    addr <- elements [0, 1, 2]
    let total = lovelaceOf (walletTotal cands)
    wallet <- shuffle cands
    pure
        ( wallet
        , [Recipient addr (valueFromParts (max 0 (total - slack)) Map.empty)]
        )

{- | Any strategy, any wallet of up to seven outputs, up to three
recipients, and now and then a payment that leaves almost nothing.
-}
genScenario :: Gen Scenario
genScenario = do
    strategy <- genStrategy
    oneof
        [ do
            wallet <- genWallet 1
            Scenario strategy wallet <$> genRecipientsFor wallet
        , do
            wallet <- genWallet 1
            Scenario strategy wallet <$> genRecipientsFor wallet
        , do
            (wallet, recipients) <- genTight
            pure (Scenario strategy wallet recipients)
        ]

{- | What the wallet holds at the references a result spends, read from
the wallet and not from the values the result carries.
-}
heldBy :: Scenario -> Sel -> V
heldBy sc sel =
    mconcat
        [ candidateValue c
        | r <- map candidateRef (selectedInputs sel)
        , c <- scWallet sc
        , candidateRef c == r
        ]

{- | What a recipient is to receive once raised to the minimum ada: the
least ada, not below what was asked, that covers the minimum of an
output carrying it. Found by trying amounts in turn.
-}
expectedSent :: Recip -> V
expectedSent (Recipient a v) =
    fromMaybe (error "Support.Selection: no ada covers the minimum")
        . listToMaybe
        $ [ w
          | ada <- [lovelaceOf v ..]
          , let w = valueFromParts ada (tokensOf v)
          , ada >= outputMinimumOf a w
          ]

{- | Where the ledger's own loop stops: the declared fee is replaced by the
fee quoted for it, from zero, until a fee comes back that was seen
before; a fee that repeats itself is the answer, and in a cycle the
largest fee of the cycle is. Not the fee a selection takes: a place to
start looking.
-}
settledFee :: (Integer -> Integer) -> Integer
settledFee quote = walk [] 0
  where
    walk seen f = case quote f of
        next
            | next == f -> f
            | next `elem` (f : seen) ->
                maximum (next : takeWhile (/= next) (f : seen))
            | otherwise -> walk (f : seen) next

{- | The least of the fees given that covers its own quote, found by
trying them in turn.
-}
leastCoveringFee :: (Integer -> Integer) -> [Integer] -> Maybe Integer
leastCoveringFee quote fees = listToMaybe [f | f <- fees, quote f <= f]

{- | The transaction that pays the recipients out of the given inputs,
with every leftover token and the spare ada as change, declaring the fee
given.
-}
changeDraft
    :: [Int]
    -> [Recip]
    -> Integer
    -> Map Int Integer
    -> Integer
    -> Draft Int Int Int
changeDraft refs recipients spare leftover fee =
    Draft
        { draftInputs = refs
        , draftOutputs =
            [(recipientAddress r, expectedSent r) | r <- recipients]
        , draftChange =
            Just (valueFromParts (max 0 (spare - fee)) leftover)
        , draftFee = fee
        }

-- | How a set of inputs can pay.
data Way = WithChange Integer | WithDust
    deriving stock (Eq, Show)

{- | Whether spending these outputs, with some extra ada and the tokens
asked made good, can pay the recipients, and how: with a change when some
fee covers the quote of its own draft while the change stands, the least
such fee; else with the leftover ada as fee when no token is left over.
The rule is written out here again, fee by fee.
-}
canPay :: [Recip] -> [Cand] -> Integer -> Maybe Way
canPay recipients spent extra
    | Just fee <- least = Just (WithChange fee)
    | dust = Just WithDust
    | otherwise = Nothing
  where
    refs = sort (map candidateRef spent)
    outs = [(recipientAddress r, expectedSent r) | r <- recipients]
    asked = tokensOf (requestedTotal recipients)
    tokens = Map.unionWith max (tokensOf (walletTotal spent)) asked
    leftover = Map.filter (> 0) (Map.unionWith (-) tokens asked)
    spare =
        lovelaceOf (walletTotal spent)
            + extra
            - sum (map (lovelaceOf . snd) outs)
    quote = feeOf . changeDraft refs recipients spare leftover
    stands f =
        changeMinimumOf (valueFromParts (spare - f) leftover)
            <= spare - f
    least = leastCoveringFee quote [f | f <- [0 .. spare], stands f]
    dust =
        Map.null leftover
            && spare >= 0
            && feeOf (Draft refs outs Nothing spare) <= spare

-- | The order the inputs are tried in, as the selection reports it.
orderOf :: Scenario -> [Cand]
orderOf sc =
    inputOrder
        (scStrategy sc)
        (tokensOf (requestedTotal (scRecipients sc)))
        (scWallet sc)

{- | Every prefix of the order that holds the tokens asked, as far as the
wallet holds them, shortest first; the empty prefix only for an empty
wallet.
-}
prefixesOf :: Scenario -> [[Cand]]
prefixesOf sc =
    [ take k order
    | k <- [max (min 1 (length order)) covering .. length order]
    ]
  where
    order = orderOf sc
    asked = tokensOf (requestedTotal (scRecipients sc))
    held = tokensOf (walletTotal order)
    goal = Map.intersectionWith min asked held
    holds k =
        and
            [ Map.findWithDefault 0 t (tokensOf (walletTotal (take k order))) >= q
            | (t, q) <- Map.toList goal
            ]
    covering = head' [k | k <- [0 .. length order], holds k]
    head' = fromMaybe (length order) . listToMaybe

-- | The smallest prefix that can pay, and how.
smallestPrefix :: Scenario -> Maybe ([Cand], Way)
smallestPrefix sc
    | not (Map.null missing) = Nothing
    | otherwise =
        listToMaybe
            [ (p, w)
            | p <- prefixesOf sc
            , Just w <- [canPay (scRecipients sc) p 0]
            ]
  where
    held = tokensOf (walletTotal (scWallet sc))
    missing =
        Map.filterWithKey
            (\t q -> Map.findWithDefault 0 t held < q)
            (tokensOf (requestedTotal (scRecipients sc)))

{- | The least extra ada that lets the best prefix pay, with the ada that
prefix holds: found by trying extra ada in turn, prefix by prefix, the
first of equal ones kept.
-}
leastExtraAda :: Scenario -> (Integer, Integer)
leastExtraAda sc =
    foldr1
        (\a b -> if fst a <= fst b then a else b)
        [ (extra p, lovelaceOf (walletTotal p))
        | p <- prefixesOf sc
        ]
  where
    extra p =
        fromMaybe (error "Support.Selection: no extra ada lets it pay")
            . listToMaybe
            $ [m | m <- [0 .. 800], isJust (canPay (scRecipients sc) p m)]

{- | A fee function of the shape the contract allows, and no other: a
base, steps that raise the quote once the declared fee reaches a
threshold, and for a draft with a change a constant, a price for each
token it carries, and steps that raise the quote once the change's ada
reaches a threshold. It never decreases as the fee or the ada of the
change grows, and no draft costs more than the sum of everything.
Steps in the change are what make the quote fall as a larger fee shrinks
the change.
-}
data FeeShape = FeeShape
    { fsBase :: Integer
    , fsFeeSteps :: [(Integer, Integer)]
    -- ^ Threshold on the declared fee and what it adds.
    , fsChange :: Integer
    , fsToken :: Integer
    , fsChangeSteps :: [(Integer, Integer)]
    -- ^ Threshold on the ada of the change and what it adds.
    }
    deriving stock (Show)

-- | The minimum fee of a draft under the shape.
shapeQuote :: FeeShape -> Draft Int Int Int -> Integer
shapeQuote fs d =
    fsBase fs
        + sum [a | (t, a) <- fsFeeSteps fs, draftFee d >= t]
        + maybe 0 withChange (draftChange d)
  where
    withChange c =
        fsChange fs
            + fsToken fs * entries c
            + sum [a | (t, a) <- fsChangeSteps fs, lovelaceOf c >= t]

{- | The minimum ada of a change under the shape: a base, a price for each
token, and a share of the ada held. A change that reaches its minimum
keeps reaching it as it holds more ada.
-}
data ChangeShape = ChangeShape
    { csBase :: Integer
    , csToken :: Integer
    , csShare :: Integer
    -- ^ One lovelace in this many of the ada held, at least two.
    }
    deriving stock (Show)

-- | The minimum ada of a change under the shape.
shapeChangeMinimum :: ChangeShape -> V -> Integer
shapeChangeMinimum cs v =
    csBase cs
        + csToken cs * entries v
        + lovelaceOf v `div` csShare cs

{- | One output funds one recipient who asks for ada only, under a fee
function and a change minimum of the contract. The output may hold a
token the recipient does not ask for.
-}
data Closing = Closing
    { clFee :: FeeShape
    , clChange :: ChangeShape
    , clAda :: Integer
    , clToken :: Maybe Integer
    , clAsk :: Integer
    }
    deriving stock (Show)

genClosing :: Gen Closing
genClosing = do
    fee <- do
        base <- chooseInteger (0, 6)
        nf <- elements [0, 1, 2, 3]
        fsteps <-
            vectorOf nf ((,) <$> chooseInteger (1, 40) <*> chooseInteger (1, 10))
        change <- chooseInteger (0, 4)
        token <- chooseInteger (0, 3)
        nc <- elements [1, 2, 2, 3]
        csteps <-
            vectorOf nc ((,) <$> chooseInteger (5, 90) <*> chooseInteger (1, 10))
        pure (FeeShape base fsteps change token csteps)
    cm <-
        ChangeShape
            <$> chooseInteger (4, 14)
            <*> chooseInteger (0, 4)
            <*> chooseInteger (2, 30)
    ada <- chooseInteger (10, 120)
    token <-
        frequency [(3, pure Nothing), (1, Just <$> chooseInteger (1, 5))]
    ask <- chooseInteger (0, 40)
    pure (Closing fee cm ada token ask)

-- | The only output of the wallet.
closingCandidate :: Closing -> Cand
closingCandidate cl =
    Candidate 0 (val (clAda cl) [(1, q) | Just q <- [clToken cl]])

-- | The recipient, who is paid at least the minimum of its output.
closingRecipient :: Closing -> Recip
closingRecipient cl = Recipient 0 (val (clAsk cl) [])

-- | The ada the output holds, less what the recipient receives.
closingSpare :: Closing -> Integer
closingSpare cl =
    clAda cl - lovelaceOf (expectedSent (closingRecipient cl))

-- | The tokens that go back to the wallet.
closingLeftover :: Closing -> Map Int Integer
closingLeftover cl = Map.fromList [(1, q) | Just q <- [clToken cl]]

-- | The draft that pays with a change and declares the fee given.
closingDraftWith :: Closing -> Integer -> Draft Int Int Int
closingDraftWith cl =
    changeDraft
        [0]
        [closingRecipient cl]
        (closingSpare cl)
        (closingLeftover cl)

{- | The least fee that covers the quote of its own draft with a change
that reaches its minimum, found by trying every fee in turn.
-}
closingLeast :: Closing -> Maybe Integer
closingLeast cl =
    leastCoveringFee
        (shapeQuote (clFee cl) . closingDraftWith cl)
        [f | f <- [0 .. spare], stands f]
  where
    spare = closingSpare cl
    stands f =
        shapeChangeMinimum
            (clChange cl)
            (valueFromParts (spare - f) (closingLeftover cl))
            <= spare - f

{- | What is left over when there is no change: the ada less the fee
of the draft without a change, when no token is left and it covers it.
-}
closingDust :: Closing -> Maybe Integer
closingDust cl
    | Map.null (closingLeftover cl)
        && spare >= 0
        && least <= spare =
        Just (spare - least)
    | otherwise = Nothing
  where
    spare = closingSpare cl
    least =
        shapeQuote
            (clFee cl)
            (Draft [0] [(0, expectedSent (closingRecipient cl))] Nothing spare)
