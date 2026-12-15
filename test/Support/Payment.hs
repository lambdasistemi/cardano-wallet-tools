{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}

{- |
Module      : Support.Payment
Description : Fixtures and generators for the payment specs
License     : Apache-2.0

Protocol parameters of the mainnet shape, a wallet of outputs holding
ada and a handful of tokens, and recipients that ask for ada and tokens,
all built from the ledger's own types. The expected values a spec
compares against are read from the ledger (its minimum ada, its minimum
fee of the signed transaction), never typed.
-}
module Support.Payment
    ( -- * Parameters and the wallet
      testParams
    , walletAddress
    , payee
    , recipientAddresses

      -- * Values
    , maryValue
    , tokenKey
    , tokenName
    , walletOutput
    , outputAt
    , lovelaceIn
    , renderAddress
    , independentNeed
    , ledgerChange
    , tokenMap

      -- * Scenarios
    , PaymentScenario (..)
    , genPaymentScenario
    , genSingleOutputShort
    ) where

import Cardano.Crypto.DSIGN (deriveVerKeyDSIGN)
import Cardano.Crypto.Hash (hashFromBytes)
import Cardano.Ledger.Address (Addr (..), serialiseAddr)
import Cardano.Ledger.Api.PParams
    ( PParams
    , emptyPParams
    , ppCoinsPerUTxOByteL
    , ppProtocolVersionL
    , ppTxFeeFixedL
    , ppTxFeePerByteL
    )
import Cardano.Ledger.Api.Tx (bodyTxL, getMinFeeTx, mkBasicTx)
import Cardano.Ledger.Api.Tx.Body
    ( feeTxBodyL
    , inputsTxBodyL
    , mkBasicTxBody
    , outputsTxBodyL
    )
import Cardano.Ledger.Api.Tx.Out
    ( TxOut
    , coinTxOutL
    , getMinCoinTxOut
    , mkBasicTxOut
    , valueTxOutL
    )
import Cardano.Ledger.BaseTypes
    ( Network (Testnet)
    , ProtVer (..)
    , TxIx (..)
    , natVersion
    )
import Cardano.Ledger.Coin
    ( Coin (..)
    , CoinPerByte (..)
    , CompactForm (..)
    )
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Credential
    ( Credential (KeyHashObj)
    , StakeReference (StakeRefBase)
    )
import Cardano.Ledger.Hashes (ScriptHash (..))
import Cardano.Ledger.Keys (VKey (..), hashKey)
import Cardano.Ledger.Mary.Value
    ( AssetName (..)
    , MaryValue (..)
    , MultiAsset (..)
    , PolicyID (..)
    )
import Cardano.Ledger.Tools (ensureMinCoinTxOut, setMinFeeTx)
import Cardano.Ledger.TxIn (TxIn (..))
import Cardano.Wallet.Tools.Ledger.Witness
    ( assembleWitnessed
    , detachedWitness
    )
import Codec.Binary.Bech32 qualified as Bech32
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Short qualified as SBS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Sequence.Strict qualified as StrictSeq
import Data.Set qualified as Set
import Data.Text (Text)
import Lens.Micro ((&), (.~), (^.))
import Support.Ledger
    ( addressOf
    , fixedKey
    , funding
    , strangerKey
    , thirdKey
    )
import Support.Selection (leastCoveringFee, settledFee)
import Test.QuickCheck
    ( Gen
    , chooseInteger
    , elements
    , frequency
    , shuffle
    , vectorOf
    )

-- | Mainnet-shaped fee and minimum-ada parameters.
testParams :: PParams ConwayEra
testParams =
    emptyPParams
        & ppTxFeePerByteL .~ CoinPerByte (CompactCoin 44)
        & ppTxFeeFixedL .~ Coin 155381
        & ppCoinsPerUTxOByteL .~ CoinPerByte (CompactCoin 4310)
        & ppProtocolVersionL .~ ProtVer (natVersion @10) 0

-- | The wallet's own address: where its outputs sit and change returns.
walletAddress :: Addr
walletAddress = addressOf fixedKey

{- | Three addresses, the last with a stake part so its outputs are larger.
| The first recipient address, a plain key address.
-}
payee :: Addr
payee = addressOf strangerKey

recipientAddresses :: [Addr]
recipientAddresses =
    [ payee
    , addressOf thirdKey
    , Addr
        Testnet
        (KeyHashObj (hashKey (VKey (deriveVerKeyDSIGN thirdKey))))
        ( StakeRefBase
            (KeyHashObj (hashKey (VKey (deriveVerKeyDSIGN strangerKey))))
        )
    ]

-- | A token of one of three policies, with one of two names.
tokenKey :: (Int, Int) -> (PolicyID, AssetName)
tokenKey (policy, name) =
    ( PolicyID
        ( ScriptHash
            ( fromMaybe
                (error "Support.Payment: not a 28-byte hash")
                ( hashFromBytes
                    (BC.pack (replicate 27 'p' <> show (policy `mod` 10)))
                )
            )
        )
    , tokenName name
    )

tokenName :: Int -> AssetName
tokenName n = AssetName (SBS.toShort (BC.pack ("tok" <> show n)))

-- | Ada and tokens as a ledger value.
maryValue :: Integer -> [((Int, Int), Integer)] -> MaryValue
maryValue ada tokens =
    MaryValue
        (Coin ada)
        ( MultiAsset
            ( Map.fromListWith
                Map.union
                [ (policy, Map.singleton name q)
                | (key, q) <- tokens
                , let (policy, name) = tokenKey key
                ]
            )
        )

-- | The @n@-th output reference of a fixed transaction.
outputAt :: Int -> TxIn
outputAt n = case funding 0 of
    TxIn txid _ -> TxIn txid (TxIx (fromIntegral n))

-- | An output of the wallet's own address.
walletOutput :: MaryValue -> TxOut ConwayEra
walletOutput = mkBasicTxOut walletAddress

{- | An address as bech32 text, spelled here from the ledger's own
serialisation: the oracle for the address a summary shows.
-}
renderAddress :: Addr -> Text
renderAddress address =
    either (error . ("Support.Payment: bech32: " <>) . show) id $ do
        hrp <- Bech32.humanReadablePartFromText "addr_test"
        pure
            ( Bech32.encodeLenient
                hrp
                (Bech32.dataPartFromBytes (serialiseAddr address))
            )

{- | What a single wallet output must hold to pay one recipient asking for the
ada given, with no change: the ada sent after the ledger raises it to the
minimum, and the ledger's own fee for that body signed with a real key.
The fee is the ledger's own loop on the signed transaction, not the
library's estimate.
-}
independentNeed :: Addr -> Integer -> (Integer, Integer)
independentNeed addr asked = (sent, fee)
  where
    out =
        ensureMinCoinTxOut testParams (mkBasicTxOut addr (maryValue asked []))
    Coin sent = out ^. coinTxOutL
    body =
        mkBasicTxBody
            & inputsTxBodyL .~ Set.singleton (outputAt 0)
            & outputsTxBodyL .~ StrictSeq.singleton out
            & feeTxBodyL .~ Coin 0
    tx = mkBasicTx body
    signed = assembleWitnessed tx [detachedWitness fixedKey tx]
    Coin fee = setMinFeeTx testParams signed 0 ^. bodyTxL . feeTxBodyL

{- | What the ledger says of a change for a payment: the fee its own loop
settles on for the body that pays the asked outputs, raised to their
minimum, out of the outputs given and returns the rest to the wallet,
signed with a real key, and whether a change that stands remains. Written
again here from the ledger's own minimum ada and minimum fee, not from the
builder.
-}
ledgerChange
    :: [(TxIn, TxOut ConwayEra)]
    -> [(Addr, MaryValue)]
    -> (Integer, Bool)
ledgerChange spent asked = (fee, stands)
  where
    sentOuts =
        [ ensureMinCoinTxOut testParams (mkBasicTxOut addr v)
        | (addr, v) <- asked
        ]
    held = mconcat (map ((^. valueTxOutL) . snd) spent)
    spare =
        lovelaceIn held
            - sum [c | out <- sentOuts, let Coin c = out ^. coinTxOutL]
    leftover =
        Map.filter (> 0) $
            Map.unionWith
                (+)
                (tokenMap held)
                (Map.map negate (tokenMap (mconcat (map snd asked))))
    changeAt :: Integer -> TxOut ConwayEra
    changeAt f =
        mkBasicTxOut
            walletAddress
            ( MaryValue
                (Coin (max 0 (spare - f)))
                ( MultiAsset
                    ( Map.fromListWith
                        Map.union
                        [ (policy, Map.singleton name q)
                        | ((policy, name), q) <- Map.toList leftover
                        ]
                    )
                )
            )
    bodyAt f =
        mkBasicTxBody
            & inputsTxBodyL .~ Set.fromList (map fst spent)
            & outputsTxBodyL .~ StrictSeq.fromList (sentOuts <> [changeAt f])
            & feeTxBodyL .~ Coin f
    quote f =
        let tx = mkBasicTx (bodyAt f)
            signed = assembleWitnessed tx [detachedWitness fixedKey tx]
            Coin least = getMinFeeTx testParams signed 0
        in  least
    -- The least fee that covers its own quote, looked for below where the
    -- ledger's own loop stops.
    settled = settledFee quote
    fee =
        fromMaybe
            settled
            (leastCoveringFee quote [max 0 (settled - 2000) .. settled])
    stands =
        spare - fee >= 0
            && (changeAt fee ^. coinTxOutL)
                >= getMinCoinTxOut testParams (changeAt fee)

-- | The tokens of a value, by policy and name, none of them zero.
tokenMap :: MaryValue -> Map (PolicyID, AssetName) Integer
tokenMap (MaryValue _ (MultiAsset m)) =
    Map.filter (/= 0) $
        Map.fromList
            [ ((policy, name), q)
            | (policy, names) <- Map.toList m
            , (name, q) <- Map.toList names
            ]

-- | The ada of a value.
lovelaceIn :: MaryValue -> Integer
lovelaceIn (MaryValue (Coin c) _) = c

-- | A wallet and what is asked of it.
data PaymentScenario = PaymentScenario
    { psWallet :: Map TxIn (TxOut ConwayEra)
    , psWalletOrder :: [TxIn]
    , psRecipients :: [(Int, MaryValue)]
    -- ^ index into 'recipientAddresses', and what it receives
    }
    deriving stock (Show)

tokenAlphabet :: [(Int, Int)]
tokenAlphabet = [(1, 1), (1, 2), (2, 1), (3, 1)]

genHeld :: Integer -> Gen [((Int, Int), Integer)]
genHeld top = do
    n <- elements [0, 0, 1, 1, 2]
    vectorOf n $
        (,) <$> elements tokenAlphabet <*> chooseInteger (1, top)

-- | A wallet of up to six outputs and one to three recipients.
genPaymentScenario :: Gen PaymentScenario
genPaymentScenario =
    frequency [(3, genGeneral), (1, genTight)]

genGeneral :: Gen PaymentScenario
genGeneral = do
    n <- elements [0 .. 6]
    outputs <- mapM output [0 .. n - 1]
    order <- shuffle (map fst outputs)
    k <- elements [1, 1, 2, 3]
    recipients <- vectorOf k recipient
    pure
        PaymentScenario
            { psWallet = Map.fromList outputs
            , psWalletOrder = order
            , psRecipients = recipients
            }
  where
    output i = do
        ada <- chooseInteger (1_000_000, 60_000_000)
        held <- genHeld 100
        pure (outputAt i, walletOutput (maryValue ada held))
    recipient = do
        i <- elements [0, 1, 2]
        ada <-
            frequency
                [ (1, pure 0)
                , (1, chooseInteger (1, 3))
                , (2, chooseInteger (1, 1_500_000))
                , (3, chooseInteger (2_000_000, 15_000_000))
                ]
        asked <- genHeld 40
        pure (i, maryValue ada (take 1 asked))

{- | Plain outputs and one recipient who asks for all but a little of
them: the rest pays the fee, is change, or is too little to be either.
-}
genTight :: Gen PaymentScenario
genTight = do
    n <- elements [1, 2 :: Int]
    held <- mapM (const (chooseInteger (5_000_000, 50_000_000))) [1 .. n]
    slack <- chooseInteger (100_000, 1_300_000)
    i <- elements [0, 1, 2]
    let outputs =
            [ (outputAt k, walletOutput (maryValue ada []))
            | (k, ada) <- zip [0 ..] held
            ]
    pure
        PaymentScenario
            { psWallet = Map.fromList outputs
            , psWalletOrder = map fst outputs
            , psRecipients = [(i, maryValue (sum held - slack) [])]
            }

{- | One wallet output of ada only and one recipient asking for more ada
than it holds: the shortfall is plain to probe.
-}
genSingleOutputShort :: Gen PaymentScenario
genSingleOutputShort = do
    held <- chooseInteger (1_000_000, 40_000_000)
    asked <- chooseInteger (held, held + 60_000_000)
    i <- elements [0, 1, 2]
    pure
        PaymentScenario
            { psWallet =
                Map.singleton (outputAt 0) (walletOutput (maryValue held []))
            , psWalletOrder = [outputAt 0]
            , psRecipients = [(i, maryValue asked [])]
            }
