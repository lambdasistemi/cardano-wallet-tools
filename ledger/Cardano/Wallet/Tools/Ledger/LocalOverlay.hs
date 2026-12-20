{- |
Module      : Cardano.Wallet.Tools.Ledger.LocalOverlay
Description : A signer's own overlay, joined to a pinned rule set package
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

A rule set package is the same for every user and is pinned by its
identity. What is the signer's own, such as the payer, cannot be in it. A
local overlay is a Turtle file of the signer that joins the graph the
rules run over, as the overlay of the package does. It does not change the
package: the identity the loader computed stays the identity of the
package.
-}
module Cardano.Wallet.Tools.Ledger.LocalOverlay
    ( -- * Reading one
      LocalOverlay
    , loadLocalOverlay

      -- * What the rules see
    , joinedLocal
    ) where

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
import Data.List (nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

{- | A signer's overlay, read: where it came from and its statements, the identifiers named as the transaction graph names
them.
-}
data LocalOverlay = LocalOverlay
    { localFile :: FilePath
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
            , localStatements =
                [Triple (rename s) p (rename o) | Triple s p o <- statements]
            }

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

-- * What the rules see

{- | The package with the statements of the overlay joined to its own, as
the rules read it. The package keeps its name, its version and its
identity.
-}
joinedLocal :: LocalOverlay -> RuleSetPackage -> RuleSetPackage
joinedLocal overlay package =
    package
        { packageOverlay =
            Just $ case packageOverlay package of
                Nothing ->
                    PackageOverlay
                        { overlayFile = localFile overlay
                        , overlayTriples = localStatements overlay
                        , overlayEntities = ""
                        }
                Just own ->
                    own
                        { overlayTriples =
                            overlayTriples own <> localStatements overlay
                        }
        }
