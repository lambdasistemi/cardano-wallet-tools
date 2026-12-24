{- |
Module      : Cardano.Wallet.Tools.Wallet.Context.Format
Description : The @context.json@ of a context layer, format 1
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The document is read strictly: every key is known or refused by name,
no key is given twice, and every value has its form. The two reserved
fields take any value, which is not looked at and is written back as it
was.
-}
module Cardano.Wallet.Tools.Wallet.Context.Format
    ( -- * The document
      Document (..)
    , Pin (..)
    , VaultRecord (..)
    , Json
    , emptyDocument

      -- * Reading and writing it
    , parseDocument
    , renderDocument
    , keyAddress
    ) where

import Cardano.Ledger.Address (Addr)
import Cardano.Tx.RuleSet
    ( PackageIdentity
    , parsePackageIdentity
    , renderPackageIdentity
    )
import Cardano.Wallet.Tools.Ledger.Recipient (parseAddress)
import Cardano.Wallet.Tools.Ledger.Rules (visible)
import Control.Monad (forM, unless)
import Data.Aeson (Value (..), encode)
import Data.Aeson.Decoding.ByteString (bsToTokens)
import Data.Aeson.Decoding.Tokens
    ( Lit (..)
    , Number (..)
    , TkArray (..)
    , TkRecord (..)
    , Tokens (..)
    )
import Data.Aeson.Key (Key)
import Data.Aeson.Key qualified as Key
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BSL
import Data.List (find, group, sort)
import Data.Text (Text)
import Data.Text qualified as T
import System.FilePath (isAbsolute)

-- | A rule set package the layer pins.
data Pin = Pin
    { pinName :: Text
    -- ^ what the settings call it
    , pinIdentity :: PackageIdentity
    -- ^ the identity the package must have
    , pinDirectory :: FilePath
    -- ^ where it is read from, absolute
    }
    deriving stock (Eq, Show)

-- | The address expected of the key in a vault.
data VaultRecord = VaultRecord
    { recordVault :: FilePath
    -- ^ the vault, absolute
    , recordLabel :: Maybe Text
    -- ^ the label of the identity inside the vault, when there is one
    , recordAddress :: Text
    -- ^ the address, as bech32
    }
    deriving stock (Eq, Show)

-- | A JSON value that keeps the order and the repetition of its keys.
data Json
    = JObject [(Key, Json)]
    | JArray [Json]
    | JValue Value
    deriving stock (Eq, Show)

-- | What @context.json@ says.
data Document = Document
    { documentPins :: [Pin]
    -- ^ the pins, in file order
    , documentVaults :: [VaultRecord]
    -- ^ the vault records, in file order
    , documentReserved :: [(Text, Json)]
    -- ^ the reserved fields present, by name
    }
    deriving stock (Eq, Show)

-- | The document of a layer just created.
emptyDocument :: Document
emptyDocument = Document [] [] []

-- | The reserved top-level fields.
reservedFields :: [Text]
reservedFields = ["chainBackend", "locknessAnchors"]

{- | The address a text spells, when it pays to a key: not a script, not
a stake address, not a Byron address.
-}
keyAddress :: Text -> Either Text Addr
keyAddress text = case parseAddress (T.unpack text) of
    Left why ->
        Left (visible text <> " is not an address of a key: " <> T.pack why)
    Right address -> Right address

-- | The document the bytes spell, or why they spell none.
parseDocument :: ByteString -> Either Text Document
parseDocument bytes = do
    json <- readJson bytes
    top <- object "the document" json
    formatOf top
    known
        "the document"
        (["format", "packages", "vaults"] <> reservedFields)
        $ filter (not . isReserved . fst) top
    once "the document" top
    pins <- arrayAt "the document" "packages" top >>= traverse pinOf
    vaults <- arrayAt "the document" "vaults" top >>= traverse recordOf
    unique "package" (visible . pinName) (map pinName pins) pins
    unique
        "vault record"
        (visible . T.pack . recordVault)
        [(recordVault r, recordLabel r) | r <- vaults]
        vaults
    pure
        Document
            { documentPins = pins
            , documentVaults = vaults
            , documentReserved =
                [ (Key.toText k, v)
                | (k, v) <- top
                , isReserved k
                ]
            }
  where
    isReserved k = Key.toText k `elem` reservedFields

formatOf :: [(Key, Json)] -> Either Text ()
formatOf top = case [v | (k, v) <- top, k == "format"] of
    [] -> Left "the key format is missing"
    [JValue (Number 1)] -> Right ()
    [other] ->
        Left
            ( "the format "
                <> visible (T.pack (BC.unpack (renderJson other)))
                <> " is not one this version reads: it reads 1"
            )
    _ -> Left "the key format is given twice"

readJson :: ByteString -> Either Text Json
readJson bytes = do
    (json, rest) <- value (bsToTokens bytes)
    unless (BC.all (`elem` (" \t\r\n" :: String)) rest) $
        Left "it is not one JSON value"
    pure json
  where
    value
        :: Tokens k String -> Either Text (Json, k)
    value = \case
        TkLit literal k ->
            Right
                ( JValue $ case literal of
                    LitNull -> Null
                    LitTrue -> Bool True
                    LitFalse -> Bool False
                , k
                )
        TkText text k -> Right (JValue (String text), k)
        TkNumber number k ->
            Right
                ( JValue . Number $ case number of
                    NumInteger n -> fromInteger n
                    NumDecimal s -> s
                    NumScientific s -> s
                , k
                )
        TkArrayOpen items -> do
            (found, k) <- array items
            pure (JArray found, k)
        TkRecordOpen pairs -> do
            (found, k) <- record pairs
            pure (JObject found, k)
        TkErr _ -> notJson
    array
        :: TkArray k String -> Either Text ([Json], k)
    array = \case
        TkItem tokens -> do
            (item, more) <- value tokens
            (items, k) <- array more
            pure (item : items, k)
        TkArrayEnd k -> Right ([], k)
        TkArrayErr _ -> notJson
    record
        :: TkRecord k String -> Either Text ([(Key, Json)], k)
    record = \case
        TkPair key tokens -> do
            (item, more) <- value tokens
            (items, k) <- record more
            pure ((key, item) : items, k)
        TkRecordEnd k -> Right ([], k)
        TkRecordErr _ -> notJson
    notJson :: Either Text a
    notJson = Left "it is not JSON"

object :: Text -> Json -> Either Text [(Key, Json)]
object what = \case
    JObject pairs -> Right pairs
    _ -> Left (what <> " is not an object")

known :: Text -> [Text] -> [(Key, Json)] -> Either Text ()
known what keys pairs =
    case [k | (k, _) <- pairs, Key.toText k `notElem` keys] of
        [] -> Right ()
        k : _ ->
            Left ("unknown key " <> visible (Key.toText k) <> " in " <> what)

once :: Text -> [(Key, Json)] -> Either Text ()
once what pairs =
    case [k | k : _ : _ <- group (sort (map fst pairs))] of
        [] -> Right ()
        k : _ ->
            Left
                ( "the key "
                    <> visible (Key.toText k)
                    <> " is given twice in "
                    <> what
                )

required :: Text -> Text -> [(Key, Json)] -> Either Text Json
required what key pairs =
    maybe
        (Left ("the key " <> key <> " is missing in " <> what))
        (Right . snd)
        (find ((== Key.fromText key) . fst) pairs)

arrayAt :: Text -> Text -> [(Key, Json)] -> Either Text [Json]
arrayAt what key pairs =
    required what key pairs >>= \case
        JArray items -> Right items
        _ -> Left (key <> " is not a list")

textAt :: Text -> Text -> [(Key, Json)] -> Either Text Text
textAt what key pairs =
    required what key pairs >>= \case
        JValue (String text) -> Right text
        _ -> Left (key <> " in " <> what <> " is not text")

absolute :: Text -> Either Text FilePath
absolute path
    | isAbsolute (T.unpack path) = Right (T.unpack path)
    | otherwise =
        Left ("the path " <> visible path <> " is not absolute")

entry :: Text -> [Text] -> Json -> Either Text [(Key, Json)]
entry what keys json = do
    pairs <- object what json
    known what keys pairs
    once what pairs
    pure pairs

pinOf :: Json -> Either Text Pin
pinOf json = do
    pairs <- entry what ["name", "identity", "directory"] json
    name <- textAt what "name" pairs
    identity <- textAt what "identity" pairs
    directory <- textAt what "directory" pairs >>= absolute
    parsed <- case parsePackageIdentity identity of
        Left why ->
            Left ("the identity " <> visible identity <> ": " <> why)
        Right parsed -> Right parsed
    pure (Pin name parsed directory)
  where
    what = "a package"

recordOf :: Json -> Either Text VaultRecord
recordOf json = do
    pairs <- entry what ["vault", "vaultIdentity", "address"] json
    vault <- textAt what "vault" pairs >>= absolute
    label <- forM (find ((== "vaultIdentity") . fst) pairs) $ \_ ->
        textAt what "vaultIdentity" pairs
    address <- textAt what "address" pairs
    _ <- keyAddress address
    pure (VaultRecord vault label address)
  where
    what = "a vault record"

unique
    :: (Ord k) => Text -> (a -> Text) -> [k] -> [a] -> Either Text ()
unique what naming keys items =
    case [ item
         | (key, item) <- zip keys items
         , length (filter (== key) keys) > 1
         ] of
        [] -> Right ()
        item : _ ->
            Left ("the " <> what <> " " <> naming item <> " is there twice")

{- | The bytes of a document: one line for each pin and each record, in
their order, then the reserved fields as they were.
-}
renderDocument :: Document -> ByteString
renderDocument document =
    BS.concat
        [ "{\n  \"format\": 1,\n  \"packages\": "
        , listing (map pinJson (documentPins document))
        , ",\n  \"vaults\": "
        , listing (map recordJson (documentVaults document))
        , BS.concat
            [ ",\n  " <> renderJson (JValue (String name)) <> ": " <> renderJson v
            | (name, v) <- documentReserved document
            ]
        , "\n}\n"
        ]
  where
    listing [] = "[]"
    listing items =
        "[\n    "
            <> BS.intercalate ",\n    " (map renderJson items)
            <> "\n  ]"
    text = JValue . String
    pinJson pin =
        JObject
            [ ("name", text (pinName pin))
            , ("identity", text (renderPackageIdentity (pinIdentity pin)))
            , ("directory", text (T.pack (pinDirectory pin)))
            ]
    recordJson record =
        JObject $
            [("vault", text (T.pack (recordVault record)))]
                <> [("vaultIdentity", text l) | Just l <- [recordLabel record]]
                <> [("address", text (recordAddress record))]

renderJson :: Json -> ByteString
renderJson = \case
    JValue v -> BSL.toStrict (encode v)
    JArray items ->
        "[" <> BS.intercalate ", " (map renderJson items) <> "]"
    JObject pairs ->
        "{"
            <> BS.intercalate
                ", "
                [ renderJson (JValue (String (Key.toText k))) <> ": " <> renderJson v
                | (k, v) <- pairs
                ]
            <> "}"
