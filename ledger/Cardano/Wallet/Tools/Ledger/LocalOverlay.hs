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
-}
module Cardano.Wallet.Tools.Ledger.LocalOverlay
    ( -- * Reading one
      LocalOverlay
    , loadLocalOverlay

      -- * What the signer reads
    , localLine
    , markedLocal

      -- * What the rules see
    , joinedLocal
    ) where

import Cardano.Crypto.Hash (SHA256, hashToBytes, hashWith)
import Cardano.Tx.RuleSet
    ( PackageOverlay (..)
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
    )
import Cardano.Tx.Shacl.Rdf (rdfType)
import Cardano.Wallet.Tools.Ledger.Rules (visible)
import Control.Monad (forM, unless)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString.Base16 qualified as B16
import Data.List (nub, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

{- | A signer's overlay, read: where it came from, what it hashes to and
its statements, the identifiers named as the transaction graph names
them.
-}
data LocalOverlay = LocalOverlay
    { localFile :: FilePath
    , localDigest :: Text
    , localStatements :: [Triple]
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
    identifiers <- first (refused path) (identifierNodes statements)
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
            , localDigest = digestOf bytes
            , localStatements =
                [Triple (rename s) p (rename o) | Triple s p o <- statements]
            }

digestOf :: ByteString -> Text
digestOf = TE.decodeUtf8 . B16.encode . hashToBytes . hashWith @SHA256 id

{- | The IRI the transaction graph gives each identifier of the overlay:
@urn:cardano:id:\<leaf type\>:\<hex\>@. A value that is not the lowercase
hex of its leaf type would match nothing, so it is refused.
-}
identifierNodes :: [Triple] -> Either Text (Map Term Term)
identifierNodes statements =
    fmap Map.fromList . forM nodes $ \node -> do
        leaf <- literal node "leafType"
        hex <- literal node "bytesHex"
        unless (validBytes leaf hex) . Left $
            "the "
                <> leaf
                <> " bytes \""
                <> visible hex
                <> "\" are not the lowercase hex of that identifier"
        pure (node, Iri ("urn:cardano:id:" <> leaf <> ":" <> hex))
  where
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

-- * What the signer reads and what the rules see

{- | The line the view prints for the overlay: its path and the sha256 of
the file as read.
-}
localLine :: LocalOverlay -> Text
localLine overlay =
    "local overlay: "
        <> visible (T.pack (localFile overlay))
        <> " sha256:"
        <> localDigest overlay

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
