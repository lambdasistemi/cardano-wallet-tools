{- |
Module      : Cardano.Wallet.Tools.Ledger.Resolution
Description : Every reference of a bundle's signing targets, resolved offline
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

A signing target names the outputs it spends, puts up as collateral and
reads as reference inputs. A version 2 bundle carries the transactions
that made the ones no earlier target made. This module reads the
references from the decoded bodies of the targets, nothing the bundle
says about its own inputs, and resolves each against exactly one source:
an earlier signing target, or one carried producer. The identity of a
source is the hash of its body's original bytes, which the ledger keeps
when it decodes. A reference that does not resolve, a reference to a
later target, to an index that is no output or to the collateral
return, and the producers that are malformed, mis-identified, repeated,
in conflict or unused are refused by name. A version 1 bundle resolves
nothing. Pure: no file, no network.
-}
module Cardano.Wallet.Tools.Ledger.Resolution
    ( -- * Resolution
      Position (..)
    , Resolution
    , EvidenceSource (..)
    , resolveBundle
    , resolvedSoFar
    , resolutionRefusals
    , noResolution

      -- * What a resolution holds
    , resolvedOutputs
    , referencedEvidence
    , evidenceSources
    , transactionHash
    ) where

import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Api.Tx (bodyTxL, txIdTx)
import Cardano.Ledger.Api.Tx.Body
    ( collateralInputsTxBodyL
    , collateralReturnTxBodyL
    , inputsTxBodyL
    , outputsTxBodyL
    , referenceInputsTxBodyL
    )
import Cardano.Ledger.Api.Tx.Out (TxOut)
import Cardano.Ledger.BaseTypes (StrictMaybe (..), TxIx (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (TopTx, Tx, extractHash)
import Cardano.Ledger.TxIn (TxId (..), TxIn (..))
import Cardano.Wallet.Tools.Ledger.Bundle.Types
import Cardano.Wallet.Tools.Ledger.Envelope
    ( TextEnvelope (..)
    , decodeTransactionEnvelope
    )
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Lens.Micro ((^.))

type ConwayTx = Tx TopTx ConwayEra

{- | The transaction that made some of the outputs a target references:
its identity, the transaction itself and the referenced outputs, by
index, each once, in the order they were first referenced.
-}
data EvidenceSource = EvidenceSource
    { evidenceTxId :: ByteString
    -- ^ the hash of the source's body, 32 bytes
    , evidenceTx :: ConwayTx
    -- ^ the decoded source, from which only the referenced outputs are
    -- ever read
    , evidenceOutputs :: [(TxIx, TxOut ConwayEra)]
    -- ^ the outputs of the source that the target references
    }

data TargetResolution = TargetResolution
    { targetOutputs :: Map TxIn (TxOut ConwayEra)
    , targetSources :: [EvidenceSource]
    }

{- | What the references of every signing target of a bundle resolve to,
by the target's recorded identity.
-}
newtype Resolution = Resolution (Map ByteString TargetResolution)

-- | A resolution of nothing: what a version 1 bundle resolves to.
noResolution :: Resolution
noResolution = Resolution Map.empty

-- | The hash of a transaction's body, as the ledger computes a transaction id.
transactionHash :: ConwayTx -> ByteString
transactionHash tx = hashToBytes (extractHash h)
  where
    TxId h = txIdTx tx

-- | A reference's transaction id as bytes.
referenceTx :: TxIn -> ByteString
referenceTx (TxIn (TxId h) _) = hashToBytes (extractHash h)

-- | A reference's output index.
referenceIndex :: TxIn -> Int
referenceIndex (TxIn _ (TxIx n)) = fromIntegral n

-- | The envelope types read for a producer.
producerEnvelopeTypes :: [Text]
producerEnvelopeTypes =
    ["Tx ConwayEra", "Witnessed Tx ConwayEra", "Unwitnessed Tx ConwayEra"]

-- | A producer as the checks see it.
data Carried = Carried
    { carriedEntry :: Producer
    , carriedTx :: Maybe ConwayTx
    -- ^ nothing when the envelope is no complete Conway transaction
    }

carriedOf :: Producer -> Carried
carriedOf entry = Carried entry decoded
  where
    envelope = producerEnvelope entry
    decoded
        | envelopeType envelope `notElem` producerEnvelopeTypes = Nothing
        | otherwise =
            either (const Nothing) Just (decodeTransactionEnvelope envelope)

-- | The identity the references of other transactions name it by.
effectiveId :: Carried -> ByteString
effectiveId carried =
    maybe
        (producerIdentity (carriedEntry carried))
        transactionHash
        (carriedTx carried)

-- | A signing target as the checks see it.
data Target = Target ByteString (Maybe ConwayTx)

targetRecorded :: Target -> ByteString
targetRecorded (Target identity _) = identity

-- | One reference, who named it, where, and what it resolved to.
data Event
    = Resolved ByteString TxIn Position ByteString ConwayTx
    | Absorbed
    | Refused BundleRefusal

{- | The version 2 resolution and every refusal it makes, in the order of
the checks and then of the bundle. A bundle without producers has no
refusals and an empty resolution.
-}
analyse :: Bundle -> ([BundleRefusal], Resolution)
analyse bundle = case bundleProducers bundle of
    Nothing -> ([], noResolution)
    Just entries -> (refusals, Resolution resolved)
      where
        carried = map carriedOf entries
        targets =
            [ Target
                (bundleTxIdentity t)
                ( either
                    (const Nothing)
                    Just
                    (decodeTransactionEnvelope (bundleTxEnvelope t))
                )
            | t <- toList (bundleTransactions bundle)
            ]
        targetHashes =
            [ (transactionHash tx, (i, tx))
            | (i, Target _ (Just tx)) <- zip [0 :: Int ..] targets
            ]
        targetRecordedIds = map targetRecorded targets

        malformed = [c | c <- carried, Nothing <- [carriedTx c]]
        envelopeRefusals =
            [ BundleProducerEnvelope (producerIdentity (carriedEntry c))
            | c <- malformed
            ]
        identityRefusals =
            [ BundleProducerIdentity recorded actual
            | c@Carried{carriedTx = Just _} <- carried
            , let recorded = producerIdentity (carriedEntry c)
            , let actual = effectiveId c
            , recorded /= actual
            ]
        duplicateRefusals =
            [ BundleDuplicateProducer (producerIdentity e)
            | e <- repeats (map carriedEntry carried)
            ]
        distinctOnce = firstOfEach carriedEntry carried
        recordedIds = map (producerIdentity . carriedEntry) distinctOnce
        effectiveIds = map effectiveId distinctOnce
        repeatedIds = nub (repeats recordedIds <> repeats effectiveIds)
        againstTarget =
            nub
                [ i
                | c <- distinctOnce
                , i <- [producerIdentity (carriedEntry c), effectiveId c]
                , i `elem` targetRecordedIds || i `elem` map fst targetHashes
                ]
        conflicted = Set.fromList (repeatedIds <> againstTarget)
        conflictRefusals =
            [ BundleConflictingProducer i (i `elem` againstTarget)
            | i <-
                nub
                    [ i
                    | c <- distinctOnce
                    , i <- [producerIdentity (carriedEntry c), effectiveId c]
                    , i `Set.member` conflicted
                    ]
            ]
        isConflicted c =
            producerIdentity (carriedEntry c) `Set.member` conflicted
                || effectiveId c `Set.member` conflicted
        usable =
            [ (effectiveId c, (carriedEntry c, tx))
            | c <- distinctOnce
            , not (isConflicted c)
            , Just tx <- [carriedTx c]
            ]
        producerMap = Map.fromList usable
        absorbed =
            Set.fromList
                ( [ producerIdentity (carriedEntry c) | c <- distinctOnce, Nothing <- [carriedTx c]
                  ]
                    <> [ i
                       | c <- distinctOnce
                       , isConflicted c
                       , i <- [producerIdentity (carriedEntry c), effectiveId c]
                       ]
                )

        events =
            [ (identity, event)
            | (i, Target identity (Just tx)) <- zip [0 :: Int ..] targets
            , (position, ref) <- references tx
            , let event = resolveOne i identity position ref
            ]
        resolveOne i identity position ref =
            let txid = referenceTx ref
                source = case lookup txid targetHashes of
                    Just (j, source')
                        | j >= i -> Left (BundleForwardDependency identity ref position)
                        | otherwise -> Right (Just source')
                    Nothing -> case Map.lookup txid producerMap of
                        Just (_, source') -> Right (Just source')
                        Nothing
                            | txid `Set.member` absorbed -> Right Nothing
                            | otherwise -> Left (BundleMissingProducer identity ref position)
            in  case source of
                    Left refusal -> Refused refusal
                    Right Nothing -> Absorbed
                    Right (Just tx) -> indexed identity ref position txid tx
        indexed identity ref position txid tx
            | n < count = Resolved identity ref position txid tx
            | n == count && hasReturn =
                Refused (BundleCollateralReturn identity ref position)
            | otherwise = Refused (BundleOutputIndex identity ref position)
          where
            n = referenceIndex ref
            count = length (tx ^. bodyTxL . outputsTxBodyL)
            hasReturn = case tx ^. bodyTxL . collateralReturnTxBodyL of
                SJust _ -> True
                SNothing -> False

        refusedBy match = [r | (_, Refused r) <- events, match r]
        missing = refusedBy (\case BundleMissingProducer{} -> True; _ -> False)
        forward = refusedBy (\case BundleForwardDependency{} -> True; _ -> False)
        outputIndex = refusedBy (\case BundleOutputIndex{} -> True; _ -> False)
        returns = refusedBy (\case BundleCollateralReturn{} -> True; _ -> False)
        usedIds =
            Set.fromList [txid | (_, Resolved _ _ _ txid _) <- events]
                <> Set.fromList
                    [ referenceTx ref
                    | (_, Refused r) <- events
                    , Just ref <- [outOfRange r]
                    ]
        outOfRange = \case
            BundleOutputIndex _ ref _ -> Just ref
            BundleCollateralReturn _ ref _ -> Just ref
            _ -> Nothing
        extraneous =
            [ BundleExtraneousProducer (producerIdentity entry)
            | (identity, (entry, _)) <- usable
            , identity `Set.notMember` usedIds
            ]
        refusals =
            envelopeRefusals
                <> identityRefusals
                <> duplicateRefusals
                <> conflictRefusals
                <> missing
                <> forward
                <> outputIndex
                <> returns
                <> extraneous

        resolved =
            Map.fromList
                [ (identity, targetResolution identity)
                | Target identity (Just _) <- targets
                ]
        targetResolution identity =
            let mine =
                    [ (ref, txid, tx) | (i, Resolved _ ref _ txid tx) <- events, i == identity
                    ]
                outputsOf tx = toList (tx ^. bodyTxL . outputsTxBodyL)
                outputAt tx ref = outputsOf tx !! referenceIndex ref
                sourceIds = nub [txid | (_, txid, _) <- mine]
            in  TargetResolution
                    { targetOutputs =
                        Map.fromList [(ref, outputAt tx ref) | (ref, _, tx) <- mine]
                    , targetSources =
                        [ EvidenceSource
                            { evidenceTxId = txid
                            , evidenceTx = tx
                            , evidenceOutputs =
                                nubOn
                                    fst
                                    [ (TxIx (fromIntegral (referenceIndex ref)), outputAt tx ref)
                                    | (ref, txid', _) <- mine
                                    , txid' == txid
                                    ]
                            }
                        | txid <- sourceIds
                        , (_, _, tx) : _ <- [[m | m@(_, t, _) <- mine, t == txid]]
                        ]
                    }

-- | The references of a transaction, by position then body order.
references :: ConwayTx -> [(Position, TxIn)]
references tx =
    [(Spending, r) | r <- toList (body ^. inputsTxBodyL)]
        <> [(Collateral, r) | r <- toList (body ^. collateralInputsTxBodyL)]
        <> [(Reference, r) | r <- toList (body ^. referenceInputsTxBodyL)]
  where
    body = tx ^. bodyTxL

{- | Every refusal of the resolution of a bundle, in the order of the
checks and then of the bundle.
-}
resolutionRefusals :: Bundle -> [BundleRefusal]
resolutionRefusals = fst . analyse

{- | The references of a bundle that do resolve, whatever other references
it has that do not: what a refused bundle can still be judged by.
-}
resolvedSoFar :: Bundle -> Resolution
resolvedSoFar = snd . analyse

{- | The resolution of a bundle, or all its refusals. A version 1 bundle
resolves nothing and is never refused here.
-}
resolveBundle :: Bundle -> Either (NonEmpty BundleRefusal) Resolution
resolveBundle bundle = case analyse bundle of
    (refusals, resolution) -> case nonEmpty refusals of
        Nothing -> Right resolution
        Just some -> Left some

-- | Every reference of the target with that recorded identity, to its output.
resolvedOutputs
    :: Resolution -> ByteString -> Map TxIn (TxOut ConwayEra)
resolvedOutputs (Resolution targets) identity =
    maybe Map.empty targetOutputs (Map.lookup identity targets)

{- | The transactions that made outputs the target references, with only
those outputs.
-}
evidenceSources :: Resolution -> ByteString -> [EvidenceSource]
evidenceSources (Resolution targets) identity =
    maybe [] targetSources (Map.lookup identity targets)

{- | The transaction ids that made outputs the target references and
only the referenced outputs of each.
-}
referencedEvidence
    :: Resolution -> ByteString -> [(ByteString, [(TxIx, TxOut ConwayEra)])]
referencedEvidence resolution identity =
    [ (evidenceTxId s, evidenceOutputs s)
    | s <- evidenceSources resolution identity
    ]

-- * Small list helpers

-- | The identities that occur more than once, each once, in order.
repeats :: (Eq a) => [a] -> [a]
repeats xs = nub [x | (k, x) <- zip [0 :: Int ..] xs, x `elem` take k xs]

-- | The first of the entries for each key, in order.
firstOfEach :: (Eq k) => (a -> k) -> [a] -> [a]
firstOfEach key = go []
  where
    go _ [] = []
    go seen (x : xs)
        | key x `elem` seen = go seen xs
        | otherwise = x : go (key x : seen) xs

nubOn :: (Eq k) => (a -> k) -> [a] -> [a]
nubOn = firstOfEach
