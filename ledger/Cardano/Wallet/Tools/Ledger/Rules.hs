{- |
Module      : Cardano.Wallet.Tools.Ledger.Rules
Description : The signer's rule set, applied to the transactions of a bundle
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

A rule set is what the signer, never the bundle, says a transaction must
satisfy, and it reaches this module as a compiled package of the loader
of cardano-ledger-rdf: SHACL shapes with SPARQL constraints over the
graph of the decoded transaction, the evidence a bundle has to carry, an
overlay naming what the signer watches, and blueprints typing the datums
of the signer's scripts. This module applies one to a bundle. It reads no
file and touches no network.

Everything here fails closed. A rule set with anything that cannot be
applied is refused whole, naming the file and the construct, and a
transaction whose graph cannot be built or checked within the limits of
the checker is refused, never passed.
-}
module Cardano.Wallet.Tools.Ledger.Rules
    ( -- * What the package says of itself
      PinStatus (..)
    , noRulesLine
    , packageLine
    , identityLine
    , packageRefusalLine

      -- * Applying it
    , evaluateBundle
    , TransactionReport (..)
    , renderTransactionReport
    , BundleRulesRefusal (..)
    , renderBundleRulesRefusal

      -- * What the signer sees
    , assetFlowLines
    , byronInputLines
    , visible
    ) where

import Cardano.Crypto.Hash.Class (hashFromTextAsHex, hashToBytes)
import Cardano.Ledger.Address (Addr (..), serialiseAddr)
import Cardano.Ledger.Api.Scripts.Data
    ( Data
    , Datum (..)
    , binaryDataToData
    )
import Cardano.Ledger.Api.Tx
    ( Tx
    , auxDataTxL
    , bodyTxL
    , mkBasicTx
    , txIdTx
    , witsTxL
    )
import Cardano.Ledger.Api.Tx.Body
    ( collateralReturnTxBodyL
    , mkBasicTxBody
    , outputsTxBodyL
    )
import Cardano.Ledger.Api.Tx.Out
    ( TxOut
    , addrTxOutL
    , datumTxOutL
    , valueTxOutL
    )
import Cardano.Ledger.Api.Tx.Wits
    ( TxDats (..)
    , datsTxWitsL
    , mkBasicTxWits
    )
import Cardano.Ledger.BaseTypes (StrictMaybe (..), TxIx (..))
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (TxLevel (TopTx))
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Hashes (ScriptHash (..), extractHash)
import Cardano.Ledger.Mary.Value
    ( AssetName (..)
    , MaryValue (..)
    , PolicyID (..)
    , flattenMultiAsset
    )
import Cardano.Ledger.TxIn (TxId (..), TxIn (..))
import Cardano.Tx.Blueprint
    ( Blueprint (..)
    , OpenValue (..)
    )
import Cardano.Tx.Graph.Emit
    ( BnodeName (..)
    , BodySection (..)
    , EmitFormat (..)
    , EmittedGraph (..)
    , Predicate (..)
    , Subject (..)
    , SubjectBlock (..)
    , emit
    , renderEmitError
    , serialize
    )
import Cardano.Tx.Graph.Emit qualified as Emit
import Cardano.Tx.Graph.Emit.Blueprint
    ( BlueprintDecodeResult (..)
    , decodeDatumForScriptHash
    )
import Cardano.Tx.RuleSet
    ( EvidenceName (..)
    , PackageOverlay (..)
    , PackageRefusal
    , RuleSetPackage (..)
    , renderPackageIdentity
    , renderPackageRefusal
    , validateWithPackage
    )
import Cardano.Tx.Shacl
    ( Literal (..)
    , Result (..)
    , Severity (..)
    , Term (..)
    , Triple (..)
    , defaultLimits
    , readTurtleGraph
    , renderRefusal
    , renderTerm
    , reportResults
    )
import Cardano.Tx.Shacl.Rdf (rdfType)
import Cardano.Tx.View (ViewName (..), renderView, renderViewError)
import Cardano.Tx.View.AssetFlow (parseTxIdHex)
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , BundleTransaction (..)
    , renderBundleRefusal
    )
import Cardano.Wallet.Tools.Ledger.Envelope
    ( decodeTransactionEnvelope
    , hexText
    )
import Cardano.Wallet.Tools.Ledger.Resolution
    ( EvidenceSource (..)
    , Resolution
    , evidenceSources
    , resolveBundle
    , resolvedOutputs
    , transactionHash
    )
import Control.Monad (unless, when)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Char
    ( GeneralCategory (Format)
    , generalCategory
    , isControl
    )
import Data.Either (partitionEithers)
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, listToMaybe)
import Data.Sequence.Strict qualified as StrictSeq
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word64)
import Lens.Micro ((&), (.~), (^.))

type ConwayTx = Tx TopTx ConwayEra

-- * What the package says of itself

{- | Whether the identity of a package was checked against a pin the
signer gave. The loader refuses a package whose identity is not the pin,
so a package that loaded under a pin has matched it.
-}
data PinStatus = IdentityMatched | IdentityNotPinned
    deriving stock (Eq, Show)

-- | The words after the identity on the line of a package.
pinStatusText :: PinStatus -> Text
pinStatusText = \case
    IdentityMatched -> ", identity matched"
    IdentityNotPinned -> ", identity not pinned"

-- | The line that says no rule set package was applied.
noRulesLine :: Text
noRulesLine = "no rules applied"

{- | The line @bundle check@ prints for the package it checked against:
name, version, identity, whether the identity was pinned, and the
vocabulary and version the package is bound to.
-}
packageLine :: PinStatus -> RuleSetPackage -> Text
packageLine pin package =
    identityLine pin package
        <> ", vocabulary "
        <> visible iri
        <> " "
        <> visible version
  where
    (iri, version) = packageVocabulary package

{- | The line @sign@ shows for the package it used: name, version and
identity, and whether the identity was pinned.
-}
identityLine :: PinStatus -> RuleSetPackage -> Text
identityLine pin package =
    "rule set: "
        <> visible (packageName package)
        <> " "
        <> visible (packageVersion package)
        <> " "
        <> renderPackageIdentity (packageId package)
        <> pinStatusText pin

{- | The one line that says a package directory was refused: the
directory, then the file and the reason as the loader writes them.
-}
packageRefusalLine :: FilePath -> PackageRefusal -> Text
packageRefusalLine directory refusal =
    "rule set refused: "
        <> visible (T.pack directory)
        <> ": "
        <> renderPackageRefusal refusal

{- | The scripts an overlay configures: every node the overlay declares
as an identifier (@rdf:type cardano:Identifier@) whose leaf type is a
script kind, with its hex bytes. The node may be blank, as the loader
renames it, or named; a script hash that only appears in a statement is
not configured.
-}
overlayScripts :: PackageOverlay -> Set ScriptHash
overlayScripts overlay =
    Set.fromList
        [ ScriptHash hash
        | node <- identifierNodes
        , [leaf] <- [literals node "leafType"]
        , leaf `elem` scriptLeaves
        , [hex] <- [literals node "bytesHex"]
        , Just hash <- [hashFromTextAsHex hex]
        ]
  where
    statements = overlayTriples overlay
    identifierNodes =
        [ s
        | Triple s p o <- statements
        , p == rdfType
        , o == Iri (cardano "Identifier")
        ]
    -- two nodes the loader renamed to one identifier leave the literals
    -- of each: they are the same value, which counts once
    literals node name =
        Set.toList . Set.fromList $
            [ literalLexical found
            | Triple s p (Lit found) <- statements
            , s == node
            , p == Iri (cardano name)
            ]
    cardano =
        ( "https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#" <>
        )

scriptLeaves :: [Text]
scriptLeaves = ["PaymentScript", "StakeScript", "ScriptHash"]

-- * Applying a rule set

-- | What the rules say about one transaction.
data TransactionReport = TransactionReport
    { reportTransaction :: Text
    -- ^ its identity, in hex
    , reportFindings :: [Result]
    -- ^ violations, warnings and information
    }
    deriving stock (Eq, Show)

-- | One line per result: severity, shape, focus node and message.
renderTransactionReport :: TransactionReport -> [Text]
renderTransactionReport (TransactionReport txid findings) =
    [ visible $
        "transaction "
            <> txid
            <> ": "
            <> severityName (resultSeverity found)
            <> ": shape "
            <> renderTerm (resultShape found)
            <> ", focus "
            <> renderTerm (resultFocus found)
            <> ": "
            <> resultMessage found
    | found <- sortOn (negate . rank . resultSeverity) findings
    ]
  where
    rank = \case
        Violation -> 2 :: Int
        Warning -> 1
        Info -> 0
    severityName = \case
        Violation -> "violation"
        Warning -> "warning"
        Info -> "information"

-- | Why a bundle is refused.
data BundleRulesRefusal
    = -- | the bundle lacks evidence the profile needs, one line each
      EvidenceRefused [Text]
    | -- | the rules could not be applied to a transaction, one line
      --       each, with the reports of the others
      RulesNotApplied [Text] [TransactionReport]
    | -- | a rule is violated; the reports of every transaction
      RulesViolated [TransactionReport]
    deriving stock (Eq, Show)

-- | The lines of a refusal.
renderBundleRulesRefusal :: BundleRulesRefusal -> [Text]
renderBundleRulesRefusal = \case
    EvidenceRefused problems -> map visible problems
    RulesNotApplied problems reports ->
        map visible problems
            <> concatMap renderTransactionReport reports
    RulesViolated reports -> concatMap renderTransactionReport reports

{- | Apply the rule set to every transaction of the bundle: the evidence
first, then the rules. The reports, when nothing refuses, hold only
warnings and information. The references of a version 2 bundle are
resolved here, from the bundle alone; a bundle whose references do not
resolve is refused with the lines of the resolution, and a version 1
bundle carries no inputs to resolve.
-}
evaluateBundle
    :: RuleSetPackage
    -> Bundle
    -> Either BundleRulesRefusal [TransactionReport]
evaluateBundle rules bundle = do
    resolution <-
        first
            (EvidenceRefused . map (T.pack . renderBundleRefusal) . toList)
            (resolveBundle bundle)
    decoded <-
        case partitionEithers (map decodeOne transactions) of
            ([], found) -> Right found
            (problems, _) -> Left (EvidenceRefused problems)
    let problems =
            [ "rules refused: the profile requires resolved-inputs,"
                <> " which a version 1 bundle does not carry"
            | ResolvedInputs `elem` packageEvidence rules
            , isNothing (bundleProducers bundle)
            ]
                <> [ problem
                   | TypedDatums `elem` packageEvidence rules
                   , (identity, txid, tx) <- decoded
                   , problem <-
                        datumProblems rules txid tx
                            <> evidenceDatumProblems
                                rules
                                txid
                                (evidenceSources resolution identity)
                   ]
    unless (null problems) $ Left (EvidenceRefused problems)
    let (failures, reports) =
            partitionEithers
                [ checkOne rules resolution target
                | target <- decoded
                ]
        violated =
            any
                (any ((== Violation) . resultSeverity) . reportFindings)
                reports
    unless (null failures) $ Left (RulesNotApplied failures reports)
    when violated $ Left (RulesViolated reports)
    pure reports
  where
    transactions = toList (bundleTransactions bundle)
    decodeOne tx =
        let txid = T.pack (hexText (bundleTxIdentity tx))
        in  case decodeTransactionEnvelope (bundleTxEnvelope tx) of
                Left why ->
                    Left
                        ( "transaction "
                            <> txid
                            <> ": cannot be decoded: "
                            <> T.pack why
                        )
                Right decodedTx ->
                    Right (bundleTxIdentity tx, txid, decodedTx)

checkOne
    :: RuleSetPackage
    -> Resolution
    -> (ByteString, Text, ConwayTx)
    -> Either Text TransactionReport
checkOne rules resolution (identity, txid, tx) =
    first
        ( \why ->
            "transaction " <> txid <> ": rules cannot be applied: " <> why
        )
        $ do
            emitted <-
                graphOf
                    (packageBlueprints rules)
                    (resolvedOutputs resolution identity)
                    (evidenceSources resolution identity)
                    tx
            graph <-
                first renderRefusal $
                    readTurtleGraph
                        defaultLimits
                        "transaction.ttl"
                        (serialize Turtle "tx" emitted)
            report <-
                first renderRefusal $
                    validateWithPackage defaultLimits rules graph
            pure
                ( TransactionReport
                    txid
                    ( map
                        ( markedEvidence
                            (evidenceFocuses (evidenceSources resolution identity) emitted)
                        )
                        (reportResults report)
                    )
                )

{- | The graph of a transaction over the outputs its references resolve
to, and the evidence of the transactions that made them: a transaction
node with its identity and, as outputs, only the referenced ones. An
evidence node is no transaction to any shape: it has no type, no
witness, no fee, no input and no validity flag, and an output that is
not referenced is not in the graph. The library cannot build a graph
for a Byron address, so that is refused before it.
-}
graphOf
    :: [(ScriptHash, Blueprint, Text)]
    -> Map TxIn (TxOut ConwayEra)
    -> [EvidenceSource]
    -> ConwayTx
    -> Either Text EmittedGraph
graphOf blueprints resolved sources tx = do
    -- both are said, so that neither hides the other
    case [ "an output is paid to a Byron address, which the transaction graph cannot hold"
         | any (isByron . (^. addrTxOutL)) (paidOutputs tx)
         ]
        <> [ referenceText ref <> byronRefusal
           | (ref, out) <- Map.toList resolved
           , isByron (out ^. addrTxOutL)
           ] of
        [] -> Right ()
        problems -> Left (T.intercalate "; " problems)
    emitted <-
        first
            (T.pack . renderEmitError)
            (emit tx resolved [] blueprints)
    evidence <- traverse evidenceBlocks sources
    pure (withEvidence emitted evidence)
  where
    isByron = \case
        AddrBootstrap{} -> True
        Addr{} -> False
    evidenceBlocks source = do
        let bare =
                evidenceTx source
                    & witsTxL .~ mkBasicTxWits
                    & auxDataTxL .~ SNothing
        when (transactionHash bare /= evidenceTxId source) $
            Left "a transaction that made an input changed its identity"
        let referenced = evidenceOutputs source
            indices = [fromIntegral ix | (TxIx ix, _) <- referenced]
        case [ix | (TxIx ix, out) <- referenced, isByron (out ^. addrTxOutL)] of
            ix : _ ->
                Left
                    ( T.pack (hexText (evidenceTxId source))
                        <> "#"
                        <> T.pack (show ix)
                        <> byronRefusal
                    )
            [] -> Right ()
        case referenced of
            [] -> pure []
            (_, stand) : _ -> do
                -- The library cannot build the graph of a Byron address, and
                -- nothing of a producer is in the graph but the outputs a
                -- reference names. So the library is given a transaction of
                -- those outputs alone, in their places, the others standing
                -- in as a copy of one of them: no address of the producer
                -- that nothing references, in an output or in the collateral
                -- return, ever reaches it.
                let kept i
                        | Just out <- lookup i [(j, o) | (TxIx j, o) <- referenced] =
                            out
                        | otherwise = stand
                    count = length (bare ^. bodyTxL . outputsTxBodyL)
                    shaped =
                        mkBasicTx
                            ( mkBasicTxBody
                                & outputsTxBodyL
                                    .~ StrictSeq.fromList
                                        [kept (fromIntegral i) | i <- [0 .. count - 1]]
                            )
                whole <-
                    first
                        (T.pack . renderEmitError)
                        (emit shaped Map.empty [] blueprints)
                -- the library named the transaction by the hash of that
                -- body: the real identity is put back
                let reput =
                        renamedBlock
                            (T.pack (hexText (transactionHash shaped)))
                            (T.pack (hexText (evidenceTxId source)))
                pure
                    ( referencedBlocks
                        indices
                        (map reput (concatMap sectionBlocks (graphBody whole)))
                    )

-- | The graph with the evidence sections after the transaction's own.
withEvidence :: EmittedGraph -> [[SubjectBlock]] -> EmittedGraph
withEvidence emitted evidence =
    emitted{graphBody = graphBody emitted <> sections}
  where
    own = concatMap sectionBlocks (graphBody emitted)
    sections =
        [ BodySection "Evidence" blocks
        | blocks <- unseen (map subjectBlockSubject own) evidence
        ]
    -- a content-derived node is one node in every graph that names it:
    -- it is written once
    unseen _ [] = []
    unseen seen (blocks : more) =
        let fresh = filter (not . sharedSeen seen) blocks
            seen' = seen <> [subjectBlockSubject b | b <- fresh]
        in  fresh : unseen seen' more
    sharedSeen seen block = case subjectBlockSubject block of
        subject@(SBnode SharedBnodeName{}) -> subject `elem` seen
        subject@(SIri iri) | "urn:cardano:id:" `T.isPrefixOf` iri -> subject `elem` seen
        _ -> False

{- | What a transaction's graph says of the outputs at these indices and
nothing else: the transaction's identity, the outputs and everything
they point at by blank node. The transaction carries no type.
-}
referencedBlocks :: [Word64] -> [SubjectBlock] -> [SubjectBlock]
referencedBlocks indices blocks =
    toList txRoot
        <> closure outputBlocks outputBlocks
  where
    txBlock =
        listToMaybe
            [ b
            | b <- blocks
            , (PRdfType, Emit.OIri "cardano:Transaction")
                `elem` subjectBlockPredicates b
            ]
    outputsOf b =
        [ iri
        | (PIri "cardano:hasOutput", Emit.OIri iri) <- subjectBlockPredicates b
        ]
    kept =
        [ iri
        | Just b <- [txBlock]
        , (n, iri) <- zip [0 :: Word64 ..] (outputsOf b)
        , n `elem` indices
        ]
    txRoot = do
        b <- txBlock
        pure
            b
                { subjectBlockPredicates =
                    [ po
                    | po@(PIri "cardano:hasTxId", _) <- subjectBlockPredicates b
                    ]
                        <> [(PIri "cardano:hasOutput", Emit.OIri iri) | iri <- kept]
                }
    outputBlocks = [b | b <- blocks, subjectBlockSubject b `elem` map SIri kept]
    pointedAt b =
        [SBnode name | (_, Emit.OBnode name) <- subjectBlockPredicates b]
            <> [ SIri iri
               | (_, Emit.OIri iri) <- subjectBlockPredicates b
               , "urn:cardano:id:" `T.isPrefixOf` iri
               ]
    closure done frontier =
        let wanted =
                [ b
                | subject <- concatMap pointedAt frontier
                , b <- blocks
                , subjectBlockSubject b == subject
                , b `notElem` done
                ]
            fresh = nubBlocks wanted
        in  if null fresh
                then done
                else closure (done <> fresh) fresh
    nubBlocks = foldr (\b acc -> b : filter (/= b) acc) []

-- | Every output the body can pay: the outputs and the collateral return.
paidOutputs :: ConwayTx -> [TxOut ConwayEra]
paidOutputs tx =
    toList (body ^. outputsTxBodyL)
        <> case body ^. collateralReturnTxBodyL of
            SJust out -> [out]
            SNothing -> []
  where
    body = tx ^. bodyTxL

{- | Outputs at a configured script whose datum the rules would not see
typed: it does not decode, it is not carried, or the transaction graph
would leave some of the decoded value out.
-}
datumProblems :: RuleSetPackage -> Text -> ConwayTx -> [Text]
datumProblems rules txid tx =
    [ "transaction "
        <> txid
        <> ": typed-datums: datum at script "
        <> scriptText script
        <> ": "
        <> why
    | out <- paidOutputs tx
    , Addr _ (ScriptHashObj script) _ <- [out ^. addrTxOutL]
    , script `Set.member` configured
    , Just why <- [untyped script (out ^. datumTxOutL)]
    ]
  where
    configured = configuredScripts rules
    TxDats carried = tx ^. witsTxL . datsTxWitsL
    untyped script = \case
        NoDatum -> Nothing
        Datum datum -> decoded script (binaryDataToData datum)
        DatumHash hash -> case Map.lookup hash carried of
            Nothing ->
                Just
                    "the output names a datum hash whose datum is not carried by the transaction"
            Just datum ->
                -- the graph types a datum carried by hash once, as the
                -- first output that names the hash
                case typedAs hash of
                    Nothing ->
                        Just
                            ( "datum "
                                <> T.pack (hexText (hashToBytes (extractHash hash)))
                                <> " is named only by the collateral return; rules cannot see it typed"
                            )
                    Just named
                        | named == Just script -> decoded script datum
                        | otherwise ->
                            Just
                                "another output names the same datum hash first, and the transaction graph types the datum as that output's"
    typedAs hash =
        listToMaybe
            [ scriptCredential (out ^. addrTxOutL)
            | out <- toList (tx ^. bodyTxL . outputsTxBodyL)
            , out ^. datumTxOutL == DatumHash hash
            ]
    scriptCredential = \case
        Addr _ (ScriptHashObj script) _ -> Just script
        _ -> Nothing
    decoded = decodedDatum rules

-- | The scripts the rule set types the datums of.
configuredScripts :: RuleSetPackage -> Set ScriptHash
configuredScripts rules =
    foldMap overlayScripts (packageOverlay rules)
        <> Set.fromList [s | (s, _, _) <- packageBlueprints rules]

-- | Why the rules would not see a datum typed, or nothing when they would.
decodedDatum
    :: RuleSetPackage -> ScriptHash -> Data ConwayEra -> Maybe Text
decodedDatum rules script datum =
    case decodeDatumForScriptHash (packageBlueprints rules) script datum of
        Decoded value _ -> unshown value
        NoBlueprintRegistered ->
            Just "no blueprint is registered for the datum of the script"
        DecodeFailed why ->
            Just
                ( "the blueprint does not decode the datum: "
                    <> T.pack (show why)
                )

{- | The same for the outputs a transaction's inputs resolve to: only the
datum its body commits to counts. A datum a producer carries in its
witnesses is no part of the body and is not used, so an output that names
a datum by hash has no datum to type.
-}
evidenceDatumProblems
    :: RuleSetPackage -> Text -> [EvidenceSource] -> [Text]
evidenceDatumProblems rules txid sources =
    [ "transaction "
        <> txid
        <> ": typed-datums: datum at script "
        <> scriptText script
        <> " of the output "
        <> T.pack (hexText (evidenceTxId source))
        <> "#"
        <> T.pack (show ix)
        <> " an input resolves to: "
        <> why
    | source <- sources
    , (TxIx ix, out) <- evidenceOutputs source
    , Addr _ (ScriptHashObj script) _ <- [out ^. addrTxOutL]
    , script `Set.member` configuredScripts rules
    , Just why <- [untyped script (out ^. datumTxOutL)]
    ]
  where
    untyped script = \case
        NoDatum -> Nothing
        Datum datum -> decodedDatum rules script (binaryDataToData datum)
        DatumHash _ ->
            Just
                "the output names a datum hash, and a datum only the producer's witnesses carry is not part of its body: it is not carried"

{- | Why the transaction graph would not show a decoded datum whole. It
holds the fields of a constructor, and a list only when it is a list of
keys and values: rules would not see anything else.
-}
unshown :: OpenValue -> Maybe Text
unshown = \case
    OpenObject fields
        | all whole fields -> Nothing
        | otherwise ->
            Just
                "the datum holds a list, which the transaction graph does not show to the rules"
    _ ->
        Just
            "the datum is not a constructor, so the transaction graph shows none of it to the rules"
  where
    whole = \case
        OpenObject fields -> all whole fields
        OpenArray entries@(_ : _) -> all entry entries
        OpenArray [] -> False
        OpenInteger _ -> True
        OpenText _ -> True
        OpenBytes _ -> True
    entry = \case
        OpenObject fields
            | Map.keys fields == ["key", "value"] -> all whole fields
        _ -> False

scriptText :: ScriptHash -> Text
scriptText (ScriptHash hash) = T.pack (hexText (hashToBytes hash))

-- * What the signer sees

{- | The asset-flow rows of one transaction of a bundle, with a row for each
input the bundle's resolution gives an output, and the names the rule
set's overlay gives: or why they cannot be shown.
-}
assetFlowLines
    :: Maybe RuleSetPackage
    -> Resolution
    -> BundleTransaction
    -> Either Text [Text]
assetFlowLines rules resolution transaction = do
    tx <-
        first T.pack $
            decodeTransactionEnvelope (bundleTxEnvelope transaction)
    -- the inputs the graph cannot hold are named by `byronInputLines`
    let graphable =
            Map.filter
                (not . isByronOutput)
                (resolvedOutputs resolution (bundleTxIdentity transaction))
    emitted <-
        graphOf
            (maybe [] packageBlueprints rules)
            graphable
            []
            tx
    let TxId bodyHash = txIdTx tx
    txid <-
        first (T.pack . show) $
            parseTxIdHex
                (T.pack (hexText (hashToBytes (extractHash bodyHash))))
    view <-
        first renderViewError $
            renderView AssetFlow (Just txid) $
                serialize
                    Turtle
                    "tx"
                    emitted
                        { graphOverlayTurtle =
                            maybe
                                BS.empty
                                overlayEntities
                                (rules >>= packageOverlay)
                        }
    pure (map visible (T.lines (TE.decodeUtf8Lenient view)))

{- | A line safe to show on a terminal: what a transaction or a rule put
in it cannot move the cursor, break the line or reorder it.
-}
visible :: Text -> Text
visible = T.map $ \c ->
    if c /= '\t' && (isControl c || generalCategory c == Format)
        then ' '
        else c

{- | A block with a spelling replaced everywhere it appears in a name, an
identifier or a literal: the way an identity is put back in the graph
of a transaction whose body was changed to build it.
-}
renamedBlock :: Text -> Text -> SubjectBlock -> SubjectBlock
renamedBlock from to block =
    SubjectBlock
        { subjectBlockSubject = subject (subjectBlockSubject block)
        , subjectBlockPredicates =
            [ (predicate p, object o)
            | (p, o) <- subjectBlockPredicates block
            ]
        }
  where
    swap = T.replace from to
    name = \case
        BnodeName n -> BnodeName (swap n)
        SharedBnodeName n -> SharedBnodeName (swap n)
    subject = \case
        SBnode n -> SBnode (name n)
        SIri iri -> SIri (swap iri)
    predicate = \case
        PIri iri -> PIri (swap iri)
        PRdfType -> PRdfType
    object = \case
        Emit.OBnode n -> Emit.OBnode (name n)
        Emit.OIri iri -> Emit.OIri (swap iri)
        Emit.OStringLit text -> Emit.OStringLit (swap text)
        other -> other

-- | What a refusal says after the reference whose output cannot be graphed.
byronRefusal :: Text
byronRefusal = ": Byron address: cannot enter the rule graph"

-- | Whether an output is paid to a Byron address.
isByronOutput :: TxOut ConwayEra -> Bool
isByronOutput out = case out ^. addrTxOutL of
    AddrBootstrap{} -> True
    Addr{} -> False

-- | A reference as @txid#index@.
referenceText :: TxIn -> Text
referenceText (TxIn (TxId hash) (TxIx ix)) =
    T.pack (hexText (hashToBytes (extractHash hash)))
        <> "#"
        <> T.pack (show ix)

{- | The nodes only the evidence of a producing transaction introduces, each
with the identity of that transaction, spelled as a result spells its
focus. A node the transaction under rules has too (a credential, an
address: they are named by what they are) is not one of them.
-}
evidenceFocuses :: [EvidenceSource] -> EmittedGraph -> Map Text Text
evidenceFocuses sources emitted =
    Map.fromList
        [ (spelling, T.pack (hexText (evidenceTxId source)))
        | (source, section) <- zip sources evidence
        , block <- sectionBlocks section
        , spelling <- spellings (subjectBlockSubject block)
        ]
  where
    evidence = [s | s <- graphBody emitted, sectionHeader s == "Evidence"]
    spellings = \case
        SBnode name -> ["_:" <> unBnodeName name]
        SIri iri -> [iri, "<" <> iri <> ">"]

{- | A result whose focus is a node only the evidence of a producing
transaction introduces says so, naming that transaction: such a node is no
signing target, though a shape that selects by a predicate sees it.
Nothing is dropped or hidden.
-}
markedEvidence :: Map Text Text -> Result -> Result
markedEvidence focuses found =
    case Map.lookup (renderTerm (resultFocus found)) focuses of
        Just hex ->
            found
                { resultMessage =
                    "focus is producer evidence, not a signing target (transaction "
                        <> hex
                        <> "): "
                        <> resultMessage found
                }
        Nothing -> found

{- | The lines that stand for the inputs of a transaction whose outputs the
graph cannot hold: for each, the reference, the Byron address as the view
spells it for an output, and what the output holds, from the resolution.
They do not depend on the graph of the transaction being buildable.
-}
byronInputLines :: Resolution -> BundleTransaction -> [Text]
byronInputLines resolution transaction =
    [ "input "
        <> referenceText ref
        <> ": Byron address byron:"
        <> T.pack (hexText (serialiseAddr (out ^. addrTxOutL)))
        <> ", "
        <> T.intercalate ", " (held out)
    | (ref, out) <-
        Map.toList
            ( Map.filter
                isByronOutput
                (resolvedOutputs resolution (bundleTxIdentity transaction))
            )
    ]
  where
    held out =
        let MaryValue (Coin lovelace) assets = out ^. valueTxOutL
        in  (T.pack (show lovelace) <> " lovelace")
                : [ T.pack (show amount)
                    <> " "
                    <> T.pack (hexText (hashToBytes hash))
                    <> "."
                    <> T.pack (hexText (SBS.fromShort name))
                  | (PolicyID (ScriptHash hash), AssetName name, amount) <-
                        flattenMultiAsset assets
                  ]
