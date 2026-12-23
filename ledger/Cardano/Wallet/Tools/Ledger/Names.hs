{- |
Module      : Cardano.Wallet.Tools.Ledger.Names
Description : Who an address or a key is, and which file says so
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The names on the signer's view. A name is a label one of two files gives
an identifier: the overlay of the rule set package, or the signer's own
keys file, whose names are marked @[mine]@. Which file a label was read
from is carried with it, never guessed from its text. This module is the
one place that spells a name or a mark: a row asks it for the text of an
address, a key hash, a credential or a signer entry, and gets the value
and its name together, @unnamed@ when neither file has one.

Square brackets on those rows are written here, so a label has none of
its own: they are shown as parentheses, and control and format
characters are replaced, the tab too.
-}
module Cardano.Wallet.Tools.Ledger.Names
    ( Names
    , namesOf
    , namesSourceLine

      -- * Identifiers
    , Identifier
    , stakeIdentifier

      -- * Addresses and owners
    , addressSpelling
    , addressNamed
    , ownerNamed
    , rewardsNamed
    , accountNamed

      -- * Keys, credentials, scripts
    , requiredSignerNamed
    , credentialNamed
    , poolNamed
    , scriptLabel
    , policyLabel
    , spentLabel

      -- * The bundle's signer list
    , signerListLines
    , signerEntry
    ) where

import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Address
    ( AccountAddress (..)
    , AccountId (..)
    , Addr (..)
    , decodeAddrEither
    , serialiseAddr
    )
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Hashes (ScriptHash (..))
import Cardano.Ledger.Keys (KeyHash (..))
import Cardano.Tx.RuleSet (PackageOverlay (..), RuleSetPackage (..))
import Cardano.Tx.Shacl
    ( Literal (..)
    , Term (..)
    , Triple (..)
    )
import Cardano.Tx.Shacl.Rdf (rdfType)
import Cardano.Wallet.Tools.Ledger.Address (accountText, addressText)
import Cardano.Wallet.Tools.Ledger.Bundle (signerPlaces)
import Cardano.Wallet.Tools.Ledger.Envelope (hexText)
import Cardano.Wallet.Tools.Ledger.LocalOverlay
    ( LocalOverlay
    , holdsLayerKeys
    , localStatements
    )
import Cardano.Wallet.Tools.Ledger.Rules (visible)
import Codec.Binary.Bech32 qualified as Bech32
import Data.ByteString (ByteString)
import Data.ByteString.Base16 qualified as B16
import Data.Char (GeneralCategory (..), generalCategory)
import Data.List (nub, sort)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

{- | What an identifier is: its kind, such as @PaymentKey@, and its bytes.
A payment key, a stake key and a script of the same bytes are three
identifiers.
-}
type Identifier = (Text, ByteString)

{- | A label of one file: a name, or the address of the identifier it
labels, which is no name.
-}
data Label = Named Text | ItsAddress
    deriving stock (Eq, Ord)

-- | The labels of each identifier in one file.
type Labels = Map Identifier [Label]

-- | The names of a view: the two files' labels and the signer list.
data Names = Names
    { packageLabels :: Labels
    , ownLabels :: Labels
    , listed :: NonEmpty Text
    }

{- | The names of a view of a bundle with these signers. An own keys file
joins a rule set package: with no package there is no name at all.
-}
namesOf
    :: Maybe RuleSetPackage
    -> Maybe LocalOverlay
    -> NonEmpty Text
    -> Names
namesOf rules local =
    Names (labelsIn described package) (labelsIn described own)
  where
    package = foldMap overlayTriples (rules >>= packageOverlay)
    own = maybe [] localStatements (rules *> local)
    -- an identifier one file describes may be named by the other
    described = identifierOf (package <> own)

{- | The line of the view that says where its names come from. The own
keys of a context layer are named beside the local overlay.
-}
namesSourceLine :: Maybe RuleSetPackage -> Maybe LocalOverlay -> Text
namesSourceLine rules local = case rules of
    Just _ ->
        "names: from the rule set package, or from your "
            <> own
            <> " when marked [mine]; unnamed: neither names it"
    Nothing ->
        "names: none, no rule set package is applied; every address and key is unnamed"
  where
    own
        | any holdsLayerKeys local = "context layer or local overlay"
        | otherwise = "local overlay"

-- * Reading a file

{- | The labels of the entities of one file, for the identifiers each
declares it has.
-}
labelsIn :: (Term -> Maybe Identifier) -> [Triple] -> Labels
labelsIn described statements =
    Map.fromListWith
        (<>)
        [ (identifier, map (labelOf identifier) labels)
        | entity <- entities
        , let labels =
                filter
                    hasSomethingVisible
                    (literals statements entity (rdfs "label"))
        , not (null labels)
        , node <- objects statements entity (cardano "hasIdentifier")
        , Just identifier <- [described node]
        ]
  where
    entities =
        nub
            [ s
            | Triple s p o <- statements
            , p == rdfType
            , o == Iri (cardano "Entity")
            ]

{- | The kind and bytes of an identifier node: what it is described as, or,
for a node that is not described, what its canonical IRI says.
-}
identifierOf :: [Triple] -> Term -> Maybe Identifier
identifierOf statements node =
    case ( literals statements node (cardano "leafType")
         , literals statements node (cardano "bytesHex")
         ) of
        ([leaf], [hex]) -> decoded leaf hex
        ([], [])
            | Iri iri <- node
            , Just rest <- T.stripPrefix "urn:cardano:id:" iri
            , [leaf, hex] <- T.splitOn ":" rest ->
                decoded leaf hex
        _ -> Nothing
  where
    decoded leaf hex =
        either
            (const Nothing)
            (Just . (,) leaf)
            (B16.decode (TE.encodeUtf8 hex))

objects :: [Triple] -> Term -> Text -> [Term]
objects statements subject predicate =
    [ o
    | Triple s p o <- statements
    , s == subject
    , p == Iri predicate
    ]

literals :: [Triple] -> Term -> Text -> [Text]
literals statements subject predicate =
    nub
        [ literalLexical found
        | Lit found <- objects statements subject predicate
        ]

cardano :: Text -> Text
cardano =
    ( "https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#" <>
    )

rdfs :: Text -> Text
rdfs = ("http://www.w3.org/2000/01/rdf-schema#" <>)

labelOf :: Identifier -> Text -> Label
labelOf identifier label
    | (addressOfText (T.strip label) >>= paymentIdentifier)
        == Just identifier =
        ItsAddress
    | otherwise = Named (cleaned label)

-- | Whether a label has a character a terminal shows something for.
hasSomethingVisible :: Text -> Bool
hasSomethingVisible = T.any $ \c ->
    generalCategory c `notElem` unseen && c `notElem` blankLetters
  where
    unseen =
        [ Space
        , LineSeparator
        , ParagraphSeparator
        , NonSpacingMark
        , SpacingCombiningMark
        , EnclosingMark
        , Control
        , Format
        ]
    -- letters and symbols that are drawn as nothing
    blankLetters = "\x115F\x1160\x3164\xFFA0\x2800" :: String

{- | A label as a row writes it: control and format characters replaced,
the tab too, and no square bracket.
-}
cleaned :: Text -> Text
cleaned = T.map plain . visible
  where
    plain = \case
        '\t' -> ' '
        '[' -> '('
        ']' -> ')'
        c -> c

-- * The one rendering of a name

{- | The name of what the identifiers are: the package's labels, then the
own keys file's, each marked @[mine]@, each group in alphabetical order.
An own keys file whose only labels are addresses gives @[mine]@ alone.
Nothing when neither file names it.
-}
knownName :: Names -> [Identifier] -> Maybe Text
knownName names identifiers =
    case given packageLabels <> mine of
        [] -> Nothing
        parts -> Just (T.intercalate ", " parts)
  where
    labels field =
        concatMap
            (\i -> Map.findWithDefault [] i (field names))
            identifiers
    given field = sort (nub [t | Named t <- labels field])
    mine = case given ownLabels of
        [] -> ["[mine]" | ItsAddress `elem` labels ownLabels]
        own -> map (<> " [mine]") own

-- | The name in parentheses after a value, @unnamed@ when it has none.
said :: Names -> Identifier -> Text
said names identifier =
    parenthesised (fromMaybe "unnamed" (knownName names [identifier]))

-- | The name in parentheses, or nothing at all when there is none.
saidWhenNamed :: Names -> [Identifier] -> Text
saidWhenNamed names = foldMap parenthesised . knownName names

parenthesised :: Text -> Text
parenthesised name = " (" <> name <> ")"

-- * Signer places

-- | @bundle signer@ and every place the key has in the list.
signerEntry :: NonEmpty Text -> ByteString -> Maybe Text
signerEntry signers keyHash = case signerPlaces signers keyHash of
    [] -> Nothing
    places ->
        Just $
            "bundle signer "
                <> T.intercalate ", " (map showT places)

-- | The mark of a payment key that is in the signer list.
keyMark :: Names -> ByteString -> Maybe Text
keyMark names keyHash =
    (\entry -> " [" <> entry <> "]")
        <$> signerEntry (listed names) keyHash

{- | The mark after the name of an address: only its payment key is
compared with the signers, never a script of the same bytes.
-}
addressMark :: Names -> Addr -> Text
addressMark names = \case
    Addr _ (KeyHashObj (KeyHash hash)) _ ->
        fromMaybe "" (keyMark names (hashToBytes hash))
    _ -> ""

-- * Addresses and owners

-- | An address as bech32 text, or as @byron:@ and hex for a Byron address.
addressSpelling :: Addr -> Text
addressSpelling address = case address of
    Addr{} -> addressText address
    AddrBootstrap{} ->
        "byron:" <> T.pack (hexText (serialiseAddr address))

-- | The identifier of the payment credential of an address.
paymentIdentifier :: Addr -> Maybe Identifier
paymentIdentifier = \case
    Addr _ (KeyHashObj (KeyHash hash)) _ ->
        Just ("PaymentKey", hashToBytes hash)
    Addr _ (ScriptHashObj (ScriptHash hash)) _ ->
        Just ("PaymentScript", hashToBytes hash)
    AddrBootstrap{} -> Nothing

paymentName :: Names -> Addr -> Maybe Text
paymentName names address =
    paymentIdentifier address >>= knownName names . pure

-- | An address, its name and its mark, as an output or input row has them.
addressNamed :: Names -> Addr -> Text
addressNamed names address =
    addressSpelling address
        <> parenthesised (fromMaybe "unnamed" (paymentName names address))
        <> addressMark names address

{- | An owner of the net flow that pays with an address: its name, or the
address when it has none.
-}
ownerNamed :: Names -> Addr -> Text
ownerNamed names address =
    case paymentName names address of
        Just name -> name <> addressMark names address
        Nothing -> addressNamed names address

-- | The identifier of a stake credential.
stakeIdentifier :: Credential r -> Identifier
stakeIdentifier = \case
    KeyHashObj (KeyHash hash) -> ("StakeKey", hashToBytes hash)
    ScriptHashObj (ScriptHash hash) -> ("StakeScript", hashToBytes hash)

-- | A reward account and the name of its stake credential.
accountNamed :: Names -> AccountAddress -> Text
accountNamed names account@(AccountAddress _ (AccountId credential)) =
    accountText account <> said names (stakeIdentifier credential)

{- | The owner of a withdrawal in the net flow: the rewards of the name of
its stake credential, or of its account when it has none.
-}
rewardsNamed :: Names -> AccountAddress -> Text
rewardsNamed names account@(AccountAddress _ (AccountId credential)) =
    "rewards of "
        <> fromMaybe
            (accountNamed names account)
            (knownName names [stakeIdentifier credential])

-- * Keys, credentials and scripts

{- | A required signer: its key hash, its name, and every place it has in
the bundle's signer list.
-}
requiredSignerNamed :: Names -> ByteString -> Text
requiredSignerNamed names keyHash =
    hexBytes keyHash
        <> said names ("PaymentKey", keyHash)
        <> fromMaybe
            " [not in the bundle's signer list]"
            (keyMark names keyHash)

{- | A credential as @key@ or @script@, its hash and the name of the bytes
under the kind of that use.
-}
credentialNamed :: Names -> (Text, Text) -> Credential r -> Text
credentialNamed names (keyKind, scriptKind) = \case
    KeyHashObj (KeyHash hash) -> one "key " keyKind (hashToBytes hash)
    ScriptHashObj (ScriptHash hash) ->
        one "script " scriptKind (hashToBytes hash)
  where
    one word kind bytes =
        word <> hexBytes bytes <> said names (kind, bytes)

-- | A pool by its id and its name.
poolNamed :: Names -> KeyHash r -> Text
poolNamed names (KeyHash hash) =
    hexBytes bytes <> said names ("PoolId", bytes)
  where
    bytes = hashToBytes hash

{- | The name of a script by its hash, whatever the use a file says the
script is for, or nothing: a script is a program, not an owner. A key of
the same bytes names nothing.
-}
scriptLabel :: Names -> ByteString -> Text
scriptLabel names bytes =
    saidWhenNamed
        names
        [ (kind, bytes)
        | kind <-
            [ "PaymentScript"
            , "StakeScript"
            , "DRepScript"
            , "CommitteeColdScript"
            , "CommitteeHotScript"
            , "Policy"
            ]
        ]

-- | The name of a minting policy, or nothing.
policyLabel :: Names -> ByteString -> Text
policyLabel names bytes = saidWhenNamed names [("Policy", bytes)]

{- | The name and mark of the address of an input a redeemer spends, or
nothing when it has no name: the row does not show the address.
-}
spentLabel :: Names -> Addr -> Text
spentLabel names address =
    foldMap
        (\name -> parenthesised name <> addressMark names address)
        (paymentName names address)

-- * The signer list

{- | The bundle's signer list, numbered from 1 in the order of the file.
Each entry is spelled from the address it decodes to.
-}
signerListLines :: Names -> [Text]
signerListLines names =
    ("bundle signers listed: " <> showT (length (listed names)))
        : [ "  " <> showT place <> ": " <> entry signer
          | (place, signer) <- zip [1 :: Int ..] (foldr (:) [] (listed names))
          ]
  where
    entry signer = case addressOfText signer of
        Just address ->
            addressSpelling address
                <> parenthesised
                    (fromMaybe "unnamed" (paymentName names address))
        Nothing -> cleaned signer <> parenthesised "unnamed"

-- | The address a bech32 text spells, when it spells one.
addressOfText :: Text -> Maybe Addr
addressOfText spelling = do
    (_, part) <-
        either (const Nothing) Just (Bech32.decodeLenient spelling)
    bytes <- Bech32.dataPartToBytes part
    either (const Nothing) Just (decodeAddrEither bytes)

hexBytes :: ByteString -> Text
hexBytes = T.pack . hexText

showT :: (Show a) => a -> Text
showT = T.pack . show
