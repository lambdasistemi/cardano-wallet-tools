{- |
Module      : Cardano.Wallet.Tools.Ledger.LocalOverlay
Description : A signer's own overlay, joined to a pinned rule set package
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

A rule set package is the same for every user and is pinned by its
identity. What is the signer's own, such as the payer, cannot be in it. A
local overlay is a Turtle file of the signer that joins the graph the
rules run over, as the overlay of the package does, and is shown in the
view as local. It does not change the package: the identity the loader
computed stays the identity of the package.

The overlay adds only: a statement about a term the package defines is
refused. And every payment key it declares must be a key the command
signs with, so the signer cannot let another address stand for their own.
-}
module Cardano.Wallet.Tools.Ledger.LocalOverlay
    ( -- * Reading one
      LocalOverlay
    , loadLocalOverlay
    , loadOwnKeys
    , holdsLayerKeys
    , localStatements
    , refuseRedefinitions
    , refuseMalformed

      -- * The keys it declares
    , declaredPaymentKeys
    , declaredKeyLines
    , refuseForeignPayers
    , refuseUncommittedKeys
    , refuseUncommittedSigner
    , joinOwnKeys

      -- * Writing one
    , payerOverlay
    , entitiesOverlay

      -- * What the signer reads
    , localLine
    , markedLocal

      -- * What the rules see
    , joinedLocal
    ) where

import Cardano.Crypto.Hash (SHA256, hashToBytes, hashWith)
import Cardano.Tx.RuleSet
    ( PackageOverlay (..)
    , PackageRule (..)
    , RuleSetPackage (..)
    )
import Cardano.Tx.Shacl
    ( Literal (..)
    , Term (..)
    , Triple (..)
    , defaultLimits
    , graphTriples
    , readTurtleGraph
    , renderRefusal
    , renderTerm
    )
import Cardano.Tx.Shacl.Rdf (rdfType)
import Cardano.Tx.Shacl.Shapes
    ( Constraint (..)
    , Shape (..)
    , ShapeSet (..)
    )
import Cardano.Wallet.Tools.Ledger.Rules (visible)
import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString.Base16 qualified as B16
import Data.Either (lefts, rights)
import Data.List (nub, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

{- | A signer's overlay, read: where it came from, the file the view
names and its statements, the identifiers named as the transaction
graph names them.
-}
data LocalOverlay = LocalOverlay
    { localFile :: FilePath
    , localSource :: Maybe (FilePath, Text)
    -- ^ the file the view names and its digest; the own keys of a
    -- context layer have none
    , localStatements :: [Triple]
    , localDefect :: Maybe Text
    -- ^ the first identifier that is not well formed, refused after the
    -- statements about the package were looked at, so a statement about a
    -- term of the package is never refused for another reason first
    , holdsLayerKeys :: Bool
    -- ^ whether the own keys of a context layer are among the statements
    }
    deriving stock (Eq, Show)

-- | One refusal line: the file and why.
refused :: FilePath -> Text -> Text
refused path why =
    "local overlay refused: " <> visible (T.pack path) <> ": " <> why

{- | Read the file as the loader reads the overlay of a package: Turtle,
every identifier of the form of its leaf type, the identifier nodes named
as the transaction graph names them, so that a rule joins the two.
-}
loadLocalOverlay :: FilePath -> ByteString -> Either Text LocalOverlay
loadLocalOverlay path bytes = do
    graph <-
        first (refused path . renderRefusal) $
            readTurtleGraph defaultLimits path bytes
    let statements = graphTriples graph
    let (identifiers, defects) = identifierNodes statements
    let rename = \case
            Blank label ->
                Map.findWithDefault
                    (Blank ("local:" <> label))
                    (Blank label)
                    identifiers
            term -> term
    pure
        LocalOverlay
            { localFile = path
            , localSource = Just (path, digestOf bytes)
            , localStatements =
                [Triple (rename s) p (rename o) | Triple s p o <- statements]
            , localDefect = refused path <$> listToMaybe defects
            , holdsLayerKeys = False
            }

{- | Read the own keys of a context layer as 'loadLocalOverlay' reads a
signer's file. The view prints no line for them.
-}
loadOwnKeys :: FilePath -> ByteString -> Either Text LocalOverlay
loadOwnKeys path bytes =
    (\overlay -> overlay{localSource = Nothing, holdsLayerKeys = True})
        <$> loadLocalOverlay path bytes

digestOf :: ByteString -> Text
digestOf = TE.decodeUtf8 . B16.encode . hashToBytes . hashWith @SHA256 id

{- | The IRI the transaction graph gives each identifier of the overlay:
@urn:cardano:id:\<leaf type\>:\<hex\>@. A value that is not the lowercase
hex of its leaf type would match nothing, so it is refused.
-}
identifierNodes :: [Triple] -> (Map Term Term, [Text])
identifierNodes statements =
    (Map.fromList (rights results), lefts results)
  where
    results = map identifier nodes
    identifier node = do
        leaf <- literal node "leafType"
        hex <- literal node "bytesHex"
        unless (validBytes leaf hex) . Left $
            "the "
                <> leaf
                <> " bytes \""
                <> visible hex
                <> "\" are not the lowercase hex of that identifier"
        pure (node, Iri ("urn:cardano:id:" <> leaf <> ":" <> hex))
    nodes =
        nub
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

govActionToken :: Text -> Bool
govActionToken token = case T.splitOn ":" token of
    [txid, index] ->
        lowerHex 64 txid
            && not (T.null index)
            && T.all (`elem` ['0' .. '9']) index
            && (index == "0" || T.head index /= '0')
            && T.length index <= 5
            && T.foldl' (\n c -> n * 10 + fromEnum c - 48) 0 index <= 65535
    _ -> False

lowerHex :: Int -> Text -> Bool
lowerHex size text = T.length text == size && T.all lowerHexDigit text

lowerHexDigit :: Char -> Bool
lowerHexDigit c = c `elem` ("0123456789abcdef" :: String)

cardano :: Text -> Text
cardano =
    ( "https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#" <>
    )

-- * Adding only

{- | A statement about a term the package defines is refused: a term of its
overlay, of the shapes of its rules, or of the vocabularies the rules are
written in. Retyping such a term is a statement about it. The refusal
names the first such statement, in the order of the terms, and the file.
-}
refuseRedefinitions
    :: RuleSetPackage -> LocalOverlay -> Either Text ()
refuseRedefinitions package overlay =
    case [ statement
         | statement@(Triple subject _ _) <- localStatements overlay
         , defines subject
         ] of
        [] -> Right ()
        Triple s p o : _ ->
            Left . refused (localFile overlay) $
                "the statement "
                    <> visible (T.unwords (map renderTerm [s, p, o]))
                    <> " "
                    <> redefinition
  where
    defines = \case
        Iri iri ->
            iri `Set.member` packageTerms package
                || any (`T.isPrefixOf` iri) vocabularies
        _ -> False

{- | An identifier of the overlay that is not well formed is refused. It is
checked after the statements about the package, which are refused first.
-}
refuseMalformed :: LocalOverlay -> Either Text ()
refuseMalformed = maybe (Right ()) Left . localDefect

-- | The words after the statement in a refusal.
redefinition :: Text
redefinition = "redefines a term the rule set package defines"

-- | The IRIs the overlay and the shapes of the package are about.
packageTerms :: RuleSetPackage -> Set Text
packageTerms package =
    Set.fromList . mapMaybe iriOf $
        [ s | Just o <- [packageOverlay package], Triple s _ _ <- overlayTriples o
        ]
            <> concat
                [ shapeNode shape : map constraintNode (shapeConstraints shape)
                | rule <- packageRules package
                , let ShapeSet shapes = ruleShapes rule
                , shape <- shapes
                ]
  where
    iriOf = \case
        Iri iri -> Just iri
        _ -> Nothing

-- | The namespaces of the vocabulary the rules and the graph use.
vocabularies :: [Text]
vocabularies =
    [ "https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/"
    , "http://www.w3.org/1999/02/22-rdf-syntax-ns#"
    , "http://www.w3.org/2000/01/rdf-schema#"
    , "http://www.w3.org/2002/07/owl#"
    , "http://www.w3.org/ns/shacl#"
    , "http://www.w3.org/2001/XMLSchema#"
    ]

-- * What the signer reads and what the rules see

{- | The line the view prints for the signer's file: its path and the
sha256 of the file as read. Own keys of a context layer have no line.
-}
localLine :: LocalOverlay -> Maybe Text
localLine overlay = line <$> localSource overlay
  where
    line (file, digest) =
        "local overlay: " <> visible (T.pack file) <> " sha256:" <> digest

{- | The package with the statements of the overlay joined to its own, as
the rules read it. The package keeps its name, its version and its
identity.
-}
joinedLocal :: LocalOverlay -> RuleSetPackage -> RuleSetPackage
joinedLocal overlay = joinStatements overlay (localStatements overlay)

{- | The package as the view reads it: the same statements, with every label
of the overlay marked as local.
-}
markedLocal :: LocalOverlay -> RuleSetPackage -> RuleSetPackage
markedLocal overlay = joinStatements overlay (map mark (localStatements overlay))
  where
    mark (Triple s p (Lit l))
        | p == Iri rdfsLabel =
            Triple s p (Lit l{literalLexical = literalLexical l <> " [local]"})
    mark statement = statement

rdfsLabel :: Text
rdfsLabel = "http://www.w3.org/2000/01/rdf-schema#label"

joinStatements
    :: LocalOverlay -> [Triple] -> RuleSetPackage -> RuleSetPackage
joinStatements overlay statements package =
    package
        { packageOverlay =
            Just $ case packageOverlay package of
                Nothing ->
                    PackageOverlay
                        { overlayFile = localFile overlay
                        , overlayTriples = statements
                        , overlayEntities = entities
                        }
                Just own ->
                    own
                        { overlayTriples = overlayTriples own <> statements
                        , overlayEntities = overlayEntities own <> entities
                        }
        }
  where
    entities = entityDeclarations statements

{- | The entities of the statements, written the way the asset-flow view
reads them; their names do not meet those of the package's entities.
-}
entityDeclarations :: [Triple] -> ByteString
entityDeclarations statements =
    TE.encodeUtf8 . T.unlines $
        [ "<urn:overlay:local-entity:"
            <> T.pack (show n)
            <> "> a cardano:Entity ; rdfs:label \""
            <> plain label
            <> "\" ; cardano:hasIdentifier <"
            <> identifier
            <> "> ."
        | (n, (entity, label)) <- zip [1 :: Int ..] labelled
        , Iri identifier <- sort (objects entity (cardano "hasIdentifier"))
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

-- * Own keys

{- | The own keys of a context layer and, when there is one, the signer's
file, as one overlay. A node the two name alike and describe otherwise
stays two nodes, so that no key takes the labels of another; a statement
both make is there once. The line of the view is the file's.
-}
joinOwnKeys :: LocalOverlay -> Maybe LocalOverlay -> LocalOverlay
joinOwnKeys own = \case
    Nothing -> own
    Just file ->
        file
            { localStatements = nub (apart file <> localStatements file)
            , holdsLayerKeys = True
            }
  where
    apart file =
        [ Triple (rename s) p (rename o)
        | Triple s p o <- localStatements own
        ]
      where
        rename = \case
            Blank label -> Blank ("own:" <> label)
            term@(Iri iri)
                | term `Set.member` clashing -> Blank ("own-iri:" <> iri)
            term -> term
        clashing =
            Set.fromList
                [ s
                | Triple s@(Iri iri) _ _ <- localStatements own
                , not ("urn:cardano:id:" `T.isPrefixOf` iri)
                , let theirs = about s (localStatements file)
                , not (Set.null theirs)
                , theirs /= about s (localStatements own)
                ]
        about node statements =
            Set.fromList [(p, o) | Triple s p o <- statements, s == node]

{- | A payment key that the signer's file declares and the own keys do
not is refused, when the own keys declare any.
-}
refuseUncommittedKeys
    :: LocalOverlay -> LocalOverlay -> Either Text ()
refuseUncommittedKeys own file =
    case [ declared
         | not (null committed)
         , declared@(hex, _) <- declaredPaymentKeys file
         , hex `notElem` committed
         ] of
        [] -> Right ()
        declared : _ ->
            Left . refused (localFile file) $
                keyPhrase declared
                    <> " is not declared by the context layer"
  where
    committed = map fst (declaredPaymentKeys own)

{- | The key that signs, by its hash, must be one the own keys declare,
when they declare any.
-}
refuseUncommittedSigner
    :: ByteString -> LocalOverlay -> Either Text ()
refuseUncommittedSigner signing own
    | null committed || hex `elem` committed = Right ()
    | otherwise =
        Left . refused (localFile own) $
            "the signing key "
                <> hex
                <> " is not one of the payment keys the context layer declares"
  where
    hex = TE.decodeUtf8 (B16.encode signing)
    committed = map fst (declaredPaymentKeys own)

-- * The keys it declares

{- | Every payment key the overlay declares, as the hex it is declared with
and the labels of the entities that name it. A key is declared by any node
with the leaf type @PaymentKey@, whatever the form of its name, by the
canonical identifier IRI wherever it is written, and so by every
@cardano:hasIdentifier@ that reaches one of them. A node of that leaf type
with no bytes is declared with no hex.
-}
declaredPaymentKeys :: LocalOverlay -> [(Text, [Text])]
declaredPaymentKeys overlay =
    [(hex, labelsOf hex) | hex <- nub (concatMap keysOf terms)]
  where
    statements = localStatements overlay
    terms = nub (concat [[s, o] | Triple s _ o <- statements])
    keysOf term = canonical term <> declared term
    canonical = \case
        Iri iri -> maybe [] pure (T.stripPrefix paymentKeyPrefix iri)
        _ -> []
    declared node
        | any isPaymentKey statements =
            case [ literalLexical bytes
                 | Triple n p (Lit bytes) <- statements
                 , n == node
                 , p == Iri (cardano "bytesHex")
                 ] of
                [] -> [noBytes]
                found -> found
        | otherwise = []
      where
        isPaymentKey (Triple n p (Lit leaf)) =
            n == node
                && p == Iri (cardano "leafType")
                && literalLexical leaf == "PaymentKey"
        isPaymentKey _ = False
    labelsOf hex =
        sort . nub $
            [ literalLexical label
            | Triple entity p target <- statements
            , p == Iri (cardano "hasIdentifier")
            , hex `elem` keysOf target
            , Triple s q (Lit label) <- statements
            , s == entity
            , q == Iri rdfsLabel
            ]

-- | The canonical IRIs of payment key identifiers start with this.
paymentKeyPrefix :: Text
paymentKeyPrefix = "urn:cardano:id:PaymentKey:"

-- | What a payment key declared with no bytes is called.
noBytes :: Text
noBytes = "(no bytes)"

{- | A payment key the overlay declares that the command does not sign with
is refused, naming the declaration. The key hashes are those of the keys
the command signs with.
-}
refuseForeignPayers :: [ByteString] -> LocalOverlay -> Either Text ()
refuseForeignPayers signing overlay =
    case listToMaybe
        [ declared
        | declared@(hex, _) <- declaredPaymentKeys overlay
        , hex `notElem` map hexOf signing
        ] of
        Nothing -> Right ()
        Just declared ->
            Left . refused (localFile overlay) $
                keyPhrase declared
                    <> " is not the key hash of a key this command signs with"
  where
    hexOf = TE.decodeUtf8 . B16.encode

{- | A payment key the overlay declares, as the words that name it: the
hex, then the labels of its entities when it has some.
-}
keyPhrase :: (Text, [Text]) -> Text
keyPhrase (hex, labels) =
    "the payment key "
        <> visible hex
        <> foldMap
            (\l -> " (" <> T.intercalate ", " (map visible l) <> ")")
            (if null labels then Nothing else Just labels)

{- | One line for each payment key the overlay declares, for a command
that opens no key: the key and its labels, and that the key is checked
when signing, where 'refuseForeignPayers' refuses a key that is not the
signer's.
-}
declaredKeyLines :: LocalOverlay -> [Text]
declaredKeyLines overlay =
    [ "local overlay: " <> keyPhrase declared <> " is checked when signing"
    | declared <- declaredPaymentKeys overlay
    ]

-- * Writing one

{- | The overlay of a signer: the payer, by the label the package's rules
match, and the same key labelled with the whole address text, as the
overlay of the registry's package writes the payer.
-}
payerOverlay :: ByteString -> Text -> Text
payerOverlay keyHash address =
    entitiesOverlay
        keyHash
        [ ("signer_payer", "signer.payer")
        , ("signer_payer_address", address)
        ]

{- | An overlay of entities that name one payment key: for each, the name
of its node and its label.
-}
entitiesOverlay :: ByteString -> [(Text, Text)] -> Text
entitiesOverlay keyHash entities =
    T.unlines $
        [ "@prefix cardano: <https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#> ."
        , "@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> ."
        , "@prefix : <urn:signer:overlay#> ."
        ]
            <> foldMap (uncurry entity) entities
  where
    hex = TE.decodeUtf8 (B16.encode keyHash)
    entity node label =
        [ ""
        , ":" <> node <> " a cardano:Entity ;"
        , "  rdfs:label \"" <> label <> "\" ;"
        , "  cardano:hasIdentifier _:" <> node <> " ."
        , ""
        , "_:" <> node <> " a cardano:Identifier ;"
        , "  cardano:leafType \"PaymentKey\" ;"
        , "  cardano:bytesHex \"" <> hex <> "\" ."
        ]
