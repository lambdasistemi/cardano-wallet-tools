{- |
Module      : Cardano.Wallet.Tools.Ledger.Rules
Description : The signer's rule set, applied to the transactions of a bundle
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

A rule set is what the signer, never the bundle, says a transaction must
satisfy: SHACL shapes with SPARQL constraints over the graph of the
decoded transaction, the evidence a bundle has to carry, an optional
overlay naming what the signer watches, and blueprints typing the datums
of the signer's scripts. This module compiles one from the bytes of its
files and applies it to a bundle. It reads no file and touches no
network.

Everything here fails closed. A rule set with anything that cannot be
applied is refused whole, naming the file and the construct, and a
transaction whose graph cannot be built or checked within the limits of
the checker is refused, never passed.
-}
module Cardano.Wallet.Tools.Ledger.Rules
    ( -- * The rule set file
      Manifest (..)
    , Evidence (..)
    , parseManifest

      -- * Compiling a rule set
    , RuleSet
    , RuleSetSources (..)
    , compileRuleSet
    , RuleSetRefusal (..)
    , renderRuleSetRefusal
    , maxSourceBytes

      -- * Applying it
    , evaluateBundle
    , TransactionReport (..)
    , renderTransactionReport
    , BundleRulesRefusal (..)
    , renderBundleRulesRefusal

      -- * What the signer sees
    , assetFlowLines
    , byronInputLines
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
    , BlueprintPreamble (..)
    , OpenValue (..)
    , parseBlueprintJSON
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
import Cardano.Tx.Graph.Rules.Load.Parse.Turtle
    ( parseRulesTurtleImportsWithFile
    )
import Cardano.Tx.Graph.Rules.Load.Types (RulesLoadError (..))
import Cardano.Tx.Shacl
    ( Limits (..)
    , Literal (..)
    , Result (..)
    , Severity (..)
    , ShapeSet
    , Term (..)
    , Triple (..)
    , defaultLimits
    , graphTriples
    , loadShapes
    , readTurtleGraph
    , renderRefusal
    , renderTerm
    , reportResults
    , validate
    )
import Cardano.Tx.Shacl.Rdf (graphFromList, rdfType)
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
import Control.Monad (forM, forM_, unless, when)
import Data.Aeson (Object, Value (..), eitherDecodeStrict, encode)
import Data.Aeson.Decoding.ByteString (bsToTokens)
import Data.Aeson.Decoding.Tokens
    ( TkArray (..)
    , TkRecord (..)
    , Tokens (..)
    )
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.ByteString.Short qualified as SBS
import Data.Char
    ( GeneralCategory (Format)
    , generalCategory
    , isControl
    )
import Data.Either (partitionEithers)
import Data.Foldable (toList)
import Data.List (nub, sortOn)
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

-- | What a bundle has to carry for the rules to mean anything.
data Evidence
    = -- | the outputs the inputs spend
      ResolvedInputs
    | -- | the signer's overlay
      OverlayEvidence
    | -- | a typed datum at every output locked by a configured script
      TypedDatums
    deriving stock (Eq, Show, Enum, Bounded)

evidenceName :: Evidence -> Text
evidenceName = \case
    ResolvedInputs -> "resolved-inputs"
    OverlayEvidence -> "overlay"
    TypedDatums -> "typed-datums"

-- | The rule set file, read: what it names, not yet what that says.
data Manifest = Manifest
    { manifestShapes :: FilePath
    -- ^ the directory of the @*.shacl.ttl@ files
    , manifestEvidence :: [Evidence]
    -- ^ what a bundle has to carry
    , manifestOverlay :: Maybe FilePath
    -- ^ the overlay file
    , manifestBlueprints :: [(ScriptHash, FilePath)]
    -- ^ the CIP-57 blueprint of each script
    }
    deriving stock (Eq, Show)

-- | Why a rule set cannot be used: the file, and what about it.
data RuleSetRefusal = RuleSetRefusal FilePath Text
    deriving stock (Eq, Show)

-- | One line naming the file and the construct.
renderRuleSetRefusal :: RuleSetRefusal -> Text
renderRuleSetRefusal (RuleSetRefusal file why) =
    visible ("rule set refused: " <> T.pack file <> ": " <> why)

-- | The most bytes a file of a rule set may hold.
maxSourceBytes :: Int
maxSourceBytes = maxInputBytes defaultLimits

{- | Read the rule set file: a JSON object with @version@ 1, @shapes@,
@evidence@ and, optionally, @overlay@ and @blueprints@. Any other key, a
key given twice, or a value of another kind is refused.
-}
parseManifest
    :: FilePath -> ByteString -> Either RuleSetRefusal Manifest
parseManifest file bytes = first (RuleSetRefusal file) $ do
    value <-
        first
            (\why -> "not valid JSON: " <> T.pack why)
            (eitherDecodeStrict bytes)
    forM_ (duplicatedKey bytes) $ \key ->
        Left ("the key " <> quoted key <> " is given twice")
    object <- case value of
        Object object -> pure object
        _ -> Left "not a JSON object"
    onlyKeys
        ["version", "shapes", "evidence", "overlay", "blueprints"]
        object
    required "version" object >>= \case
        Number 1 -> pure ()
        Number other ->
            Left ("version " <> json (Number other) <> " is not supported")
        _ -> Left "version is not a number"
    shapes <- required "shapes" object >>= path "shapes"
    evidence <-
        required "evidence" object >>= \case
            Array names -> mapM evidenceOf (toList names)
            _ -> Left "evidence is not a list"
    forM_ (repeated (map evidenceName evidence)) $ \name ->
        Left ("the evidence " <> quoted name <> " is given twice")
    overlay <- traverse (path "overlay") (KeyMap.lookup "overlay" object)
    when (OverlayEvidence `elem` evidence && null overlay) $
        Left "the evidence \"overlay\" needs an \"overlay\" file"
    blueprints <- case KeyMap.lookup "blueprints" object of
        Nothing -> pure []
        Just (Array entries) -> mapM blueprintEntry (toList entries)
        Just _ -> Left "blueprints is not a list"
    forM_ (repeated (map (scriptText . fst) blueprints)) $ \script ->
        Left ("the script " <> script <> " is given two blueprints")
    pure (Manifest shapes evidence overlay blueprints)
  where
    path key = \case
        String text | not (T.null text) -> Right (T.unpack text)
        _ -> Left (key <> " is not a file name")
    evidenceOf = \case
        String name
            | Just found <-
                lookup name [(evidenceName e, e) | e <- [minBound ..]] ->
                Right found
            | otherwise -> Left ("unknown evidence " <> quoted name)
        _ -> Left "an evidence name is not a string"
    blueprintEntry = \case
        Object entry -> do
            onlyKeys ["script", "file"] entry
            script <-
                required "script" entry >>= \case
                    String text
                        | lowerHex 56 text
                        , Just hash <- hashFromTextAsHex text ->
                            Right (ScriptHash hash)
                        | otherwise ->
                            Left
                                ( "the script "
                                    <> quoted text
                                    <> " is not a script hash of 56 lowercase hex digits"
                                )
                    _ -> Left "script is not a string"
            file' <- required "file" entry >>= path "file"
            pure (script, file')
        _ -> Left "a blueprints entry is not an object"

onlyKeys :: [Text] -> Object -> Either Text ()
onlyKeys known object =
    forM_ (map Key.toText (KeyMap.keys object)) $ \key ->
        unless (key `elem` known) $ Left ("unknown key " <> quoted key)

required :: Text -> Object -> Either Text Value
required key =
    maybe (Left ("missing key " <> quoted key)) Right
        . KeyMap.lookup (Key.fromText key)

json :: Value -> Text
json = TE.decodeUtf8Lenient . BSL.toStrict . encode

quoted :: Text -> Text
quoted text = "\"" <> text <> "\""

repeated :: [Text] -> Maybe Text
repeated items =
    case [item | item <- nub items, length (filter (== item) items) > 1] of
        item : _ -> Just item
        [] -> Nothing

-- | A key an object of the document holds more than once.
duplicatedKey :: ByteString -> Maybe Text
duplicatedKey bytes = either Just (const Nothing) (value (bsToTokens bytes))
  where
    value :: Tokens k e -> Either Text k
    value = \case
        TkLit _ k -> Right k
        TkText _ k -> Right k
        TkNumber _ k -> Right k
        TkArrayOpen items -> array items
        TkRecordOpen pairs -> record Set.empty pairs
        TkErr _ -> malformed
    array :: TkArray k e -> Either Text k
    array = \case
        TkItem item -> value item >>= array
        TkArrayEnd k -> Right k
        TkArrayErr _ -> malformed
    record :: Set Key.Key -> TkRecord k e -> Either Text k
    record seen = \case
        TkPair key rest
            | key `Set.member` seen -> Left (Key.toText key)
            | otherwise ->
                value rest >>= record (Set.insert key seen)
        TkRecordEnd k -> Right k
        TkRecordErr _ -> malformed
    -- the document has been decoded already when this is reached
    malformed = Left "malformed"

-- | The files of a rule set, read.
data RuleSetSources = RuleSetSources
    { sourcesFile :: FilePath
    -- ^ the rule set file
    , sourcesManifest :: Manifest
    , sourcesShapes :: [(FilePath, ByteString)]
    -- ^ the shape files, in name order
    , sourcesOverlay :: Maybe (FilePath, ByteString)
    , sourcesBlueprints :: [(ScriptHash, FilePath, ByteString)]
    }

-- | A rule set every part of which can be applied.
data RuleSet = RuleSet
    { ruleShapes :: ShapeSet
    , ruleEvidence :: [Evidence]
    , ruleOverlay :: Overlay
    , ruleBlueprints :: [(ScriptHash, Blueprint, Text)]
    }

-- | The overlay, as the checker and as the view read it.
data Overlay = Overlay
    { overlayTriples :: [Triple]
    , overlayEntities :: ByteString
    , overlayScripts :: Set ScriptHash
    }

noOverlay :: Overlay
noOverlay = Overlay [] BS.empty Set.empty

-- | Compile the shapes, the overlay and the blueprints.
compileRuleSet :: RuleSetSources -> Either RuleSetRefusal RuleSet
compileRuleSet sources = do
    shapes <-
        first
            (RuleSetRefusal (sourcesFile sources) . renderRefusal)
            (loadShapes defaultLimits (sourcesShapes sources))
    overlay <-
        maybe (pure noOverlay) compileOverlay (sourcesOverlay sources)
    blueprints <-
        forM (sourcesBlueprints sources) $ \(script, file, bytes) ->
            case parseBlueprintJSON (BSL.fromStrict bytes) of
                Left why ->
                    Left
                        ( RuleSetRefusal
                            file
                            ("not a CIP-57 blueprint: " <> T.pack why)
                        )
                Right blueprint ->
                    pure
                        ( script
                        , blueprint
                        , preambleTitle (blueprintPreamble blueprint)
                        )
    pure
        RuleSet
            { ruleShapes = shapes
            , ruleEvidence = manifestEvidence (sourcesManifest sources)
            , ruleOverlay = overlay
            , ruleBlueprints = blueprints
            }

{- | The overlay must be in the subset the graph library reads as
declarations of entities, and every statement of it is kept. Its blank
identifier nodes become the identifiers the transaction graph uses, so
that a rule can join the two.
-}
compileOverlay
    :: (FilePath, ByteString) -> Either RuleSetRefusal Overlay
compileOverlay (file, bytes) = do
    (imports, _) <-
        first
            (refuse . loadError)
            (parseRulesTurtleImportsWithFile file bytes)
    unless (null imports) . Left . refuse $
        "owl:imports is not followed: " <> T.intercalate ", " imports
    graph <-
        first
            (refuse . renderRefusal)
            (readTurtleGraph defaultLimits file bytes)
    let statements = graphTriples graph
    identifiers <- first refuse (identifierNodes statements)
    let rename = \case
            Blank label ->
                Map.findWithDefault
                    (Blank ("overlay:" <> label))
                    (Blank label)
                    (Map.map fst identifiers)
            term -> term
        renamed =
            [ Triple (rename s) p (rename o)
            | Triple s p o <- statements
            ]
    pure
        Overlay
            { overlayTriples = renamed
            , overlayEntities = entityDeclarations renamed
            , overlayScripts =
                Set.fromList
                    [ ScriptHash hash
                    | (_, (_, (leaf, hex))) <- Map.toList identifiers
                    , leaf `elem` scriptLeaves
                    , Just hash <- [hashFromTextAsHex hex]
                    ]
            }
  where
    refuse = RuleSetRefusal file
    loadError = \case
        ParserError _ line why ->
            "line " <> T.pack (show line) <> ": " <> why
        other -> T.pack (show other)

scriptLeaves :: [Text]
scriptLeaves = ["PaymentScript", "StakeScript", "ScriptHash"]

{- | Every identifier node of the statements: the term it becomes, with
its leaf type and bytes. A value that is not the canonical lowercase hex
of its leaf type would silently match nothing, so it is refused.
-}
identifierNodes
    :: [Triple] -> Either Text (Map Term (Term, (Text, Text)))
identifierNodes statements =
    fmap Map.fromList . forM nodes $ \node -> do
        leaf <- literal node "leafType"
        hex <- literal node "bytesHex"
        unless (validBytes leaf hex) . Left $ case leaf of
            "GovActionId" ->
                "the GovActionId "
                    <> quoted hex
                    <> " is not a transaction id in lowercase hex, a colon and an index of 0 to 65535 without leading zeros"
            "AssetClass" ->
                "the AssetClass "
                    <> quoted hex
                    <> " is not a policy id and an asset name of at most 32 bytes, in lowercase hex"
            _ ->
                "the "
                    <> leaf
                    <> " bytes "
                    <> quoted hex
                    <> " are not the lowercase hex of that identifier"
        pure
            ( node
            ,
                ( Iri ("urn:cardano:id:" <> leaf <> ":" <> hex)
                , (leaf, hex)
                )
            )
  where
    nodes =
        [ s
        | Triple s p o <- statements
        , p == rdfType
        , o == Iri (cardano "Identifier")
        ]
    literal node name =
        case [ literalLexical found
             | Triple s p (Lit found) <- statements
             , s == node
             , p == Iri (cardano name)
             ] of
            [value] -> Right value
            _ ->
                Left
                    ( "an identifier does not have exactly one cardano:"
                        <> name
                    )
    validBytes leaf hex
        | leaf == "GovActionId" = govActionToken hex
        | leaf == "AssetClass" =
            even (T.length hex)
                && T.length hex >= 56
                && T.length hex <= 120
                && T.all lowerHexDigit hex
        | leaf `elem` credentialLeaves = lowerHex 56 hex
        | otherwise = lowerHex 64 hex
    credentialLeaves =
        [ "PaymentKey"
        , "PaymentScript"
        , "StakeKey"
        , "StakeScript"
        , "ScriptHash"
        , "Policy"
        , "PoolId"
        , "DRepKey"
        , "DRepScript"
        , "CommitteeColdKey"
        , "CommitteeColdScript"
        , "CommitteeHotKey"
        , "CommitteeHotScript"
        ]

{- | The token the graph gives a governance action: the transaction id in
lowercase hex, a colon, and the index in decimal.
-}
govActionToken :: Text -> Bool
govActionToken token = case T.splitOn ":" token of
    [txid, index] -> lowerHex 64 txid && decimalIndex index
    _ -> False
  where
    decimalIndex index =
        not (T.null index)
            && T.all (`elem` ['0' .. '9']) index
            && (index == "0" || T.head index /= '0')
            && T.length index <= 5
            && T.foldl' (\n c -> n * 10 + fromEnum c - 48) 0 index <= 65535

lowerHex :: Int -> Text -> Bool
lowerHex size text = T.length text == size && T.all lowerHexDigit text

lowerHexDigit :: Char -> Bool
lowerHexDigit c = c `elem` ("0123456789abcdef" :: String)

cardano :: Text -> Text
cardano =
    ( "https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#" <>
    )

rdfsLabel :: Text
rdfsLabel = "http://www.w3.org/2000/01/rdf-schema#label"

{- | The entities of the overlay, written the way the asset-flow view
reads them.
-}
entityDeclarations :: [Triple] -> ByteString
entityDeclarations statements =
    TE.encodeUtf8 . T.unlines $
        [ "<urn:overlay:entity:"
            <> T.pack (show n)
            <> "> a cardano:Entity ; rdfs:label \""
            <> plain label
            <> "\" ; cardano:hasIdentifier <"
            <> identifier
            <> "> ."
        | (n, (entity, label)) <- zip [1 :: Int ..] labelled
        , Iri identifier <- objects entity (cardano "hasIdentifier")
        ]
  where
    labelled =
        [ (s, literalLexical label)
        | Triple s p o <- statements
        , p == rdfType
        , o == Iri (cardano "Entity")
        , Lit label <- objects s rdfsLabel
        ]
    objects s p =
        [o | Triple s' p' o <- statements, s' == s, p' == Iri p]
    plain = T.filter (\c -> c /= '"' && c /= '\\') . visible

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
    :: RuleSet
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
            | ResolvedInputs `elem` ruleEvidence rules
            , isNothing (bundleProducers bundle)
            ]
                <> [ problem
                   | TypedDatums `elem` ruleEvidence rules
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
    :: RuleSet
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
                    (ruleBlueprints rules)
                    (resolvedOutputs resolution identity)
                    (evidenceSources resolution identity)
                    tx
            graph <-
                first renderRefusal $
                    readTurtleGraph
                        defaultLimits
                        "transaction.ttl"
                        (serialize Turtle "tx" emitted)
            let joined =
                    graphFromList
                        (graphTriples graph <> overlayTriples (ruleOverlay rules))
            report <-
                first renderRefusal $
                    validate defaultLimits (ruleShapes rules) joined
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
datumProblems :: RuleSet -> Text -> ConwayTx -> [Text]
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
configuredScripts :: RuleSet -> Set ScriptHash
configuredScripts rules =
    overlayScripts (ruleOverlay rules)
        <> Set.fromList [s | (s, _, _) <- ruleBlueprints rules]

-- | Why the rules would not see a datum typed, or nothing when they would.
decodedDatum :: RuleSet -> ScriptHash -> Data ConwayEra -> Maybe Text
decodedDatum rules script datum =
    case decodeDatumForScriptHash (ruleBlueprints rules) script datum of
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
    :: RuleSet -> Text -> [EvidenceSource] -> [Text]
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
    :: Maybe RuleSet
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
            (maybe [] ruleBlueprints rules)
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
                                (overlayEntities . ruleOverlay)
                                rules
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
