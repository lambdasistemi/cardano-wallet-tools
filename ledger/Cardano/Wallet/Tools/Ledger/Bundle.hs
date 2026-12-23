{-# LANGUAGE TypeApplications #-}

{- |
Module      : Cardano.Wallet.Tools.Ledger.Bundle
Description : The bundle of unsigned transactions: types, codec, offline checks
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

A bundle is what a transaction-building tool hands an offline signer:
one JSON file holding the addresses that must sign and the unsigned
transactions in submission order. This module owns the bundle: its
types, its JSON codec and the offline consistency checks. Everything a
bundle says about itself is checked before it is signed: the recorded
identity is the hash of the decoded transaction's body, the recorded
deadline is the body's validity upper bound, the identities are
distinct, and every key hash a body requires is the key hash of an
address among the bundle's signers, and every address of its
transactions and its signers names the same kind of network, mainnet or a
test network, as the declared magic. The effects lines are the writer's
claims: carried and shown, never trusted. Whether the signers list is
complete cannot be checked offline. Pure.
-}
module Cardano.Wallet.Tools.Ledger.Bundle
    ( -- * Bundle
      Bundle (..)
    , BundleTransaction (..)
    , Producer (..)
    , Position (..)
    , bundleVersion
    , bundleVersionWithProducers

      -- * Codec
    , encodeBundle
    , decodeBundle

      -- * Identity and deadline of a body
    , bodyIdentity
    , bodyDeadline
    , bundleBytesHash

      -- * Producers
    , producerOfMaterial

      -- * Offline checks
    , BundleRefusal (..)
    , bundleRefusals
    , checkBundle
    , renderBundleRefusal
    , signerKeyHashes
    , signerPlaces
    , isNetworkRefusal
    , networkMagicMismatch
    ) where

import Cardano.Crypto.Hash (hashToBytes, hashWith)
import Cardano.Crypto.Hash.Blake2b (Blake2b_256)
import Cardano.Ledger.Address
    ( AccountAddress (..)
    , Addr (..)
    , Withdrawals (..)
    , decodeAddrEither
    , getNetwork
    )
import Cardano.Ledger.Api.Tx (bodyTxL, txIdTx)
import Cardano.Ledger.Api.Tx.Body
    ( ValidityInterval (..)
    , collateralInputsTxBodyL
    , collateralReturnTxBodyL
    , inputsTxBodyL
    , networkIdTxBodyL
    , outputsTxBodyL
    , referenceInputsTxBodyL
    , reqSignerHashesTxBodyL
    , vldtTxBodyL
    , withdrawalsTxBodyL
    )
import Cardano.Ledger.Api.Tx.Out (TxOut, addrTxOutL)
import Cardano.Ledger.BaseTypes
    ( Network (..)
    , SlotNo (..)
    , StrictMaybe (..)
    , TxIx (..)
    )
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (TopTx, Tx, extractHash)
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Keys (unKeyHash)
import Cardano.Ledger.TxIn (TxId (..), TxIn (..))
import Cardano.Wallet.Tools.Ledger.Address
    ( accountText
    , addressText
    , networkOfMagic
    )
import Cardano.Wallet.Tools.Ledger.Bundle.Types
import Cardano.Wallet.Tools.Ledger.Envelope
    ( EnvelopeRefusal (..)
    , TextEnvelope (..)
    , acceptedTransactionEnvelopeTypes
    , decodeHexText
    , decodeTransactionEnvelope
    , hexText
    , textEnvelopeOf
    )
import Cardano.Wallet.Tools.Ledger.Resolution
    ( resolveBundle
    , resolvedOutputs
    , resolvedSoFar
    )
import Codec.Binary.Bech32 qualified as Bech32
import Control.Monad (unless)
import Data.Aeson
    ( FromJSON
    , Value (..)
    , eitherDecodeStrict
    , encode
    , fromJSON
    , object
    , (.=)
    )
import Data.Aeson.Key (fromString)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Result (..))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word32, Word64)
import Lens.Micro ((^.))

{- | One line naming the failed check, carrying what it concerns and no
secret. The line starts with the name of the check and a colon:
@version@, @field@, @envelope-type@, @envelope@, @identity@,
@deadline@, @distinct-identities@, @signers@, or one of the checks of the
resolution: @producer-envelope@, @producer-identity@,
@duplicate-producer@, @conflicting-producer@, @missing-producer@,
@forward-dependency@, @output-index@, @collateral-return@ or
@extraneous-producer@; or one of the checks of the network:
@transaction-network@ and @signer-network@.
-}
renderBundleRefusal :: BundleRefusal -> String
renderBundleRefusal = \case
    BundleUnknownVersion v ->
        "version: the bundle's version is "
            <> show v
            <> ", and this codec reads versions "
            <> show bundleVersion
            <> " and "
            <> show bundleVersionWithProducers
    BundleField name why ->
        "field: the bundle's " <> name <> " field " <> why
    BundleEnvelopeWrongType found ->
        "envelope-type: the transaction envelope's type is "
            <> show (Text.unpack found)
            <> ", not one of "
            <> show (map Text.unpack acceptedTransactionEnvelopeTypes)
    BundleEnvelopeUndecodable identity ->
        "envelope: the transaction envelope recorded as "
            <> identity
            <> " does not decode to a Conway transaction"
    BundleIdentityMismatch recorded actual ->
        "identity: the transaction's recorded identity "
            <> hexText recorded
            <> " is not the hash of its body, "
            <> hexText actual
    BundleDeadlineMismatch recorded actual identity ->
        "deadline: the transaction "
            <> hexText identity
            <> " records deadline "
            <> boundText recorded
            <> " and its body's validity upper bound is "
            <> boundText actual
    BundleDuplicateIdentity identity ->
        "distinct-identities: the identity "
            <> hexText identity
            <> " names two transactions"
    BundleSignerNotCovered keyHash identity ->
        "signers: the key hash "
            <> hexText keyHash
            <> " is required by the transaction "
            <> hexText identity
            <> " and no signer address covers it"
    BundleProducerEnvelope identity ->
        "producer-envelope: the producer recorded as "
            <> hexText identity
            <> " is not a text envelope of a complete Conway transaction"
    BundleProducerIdentity recorded actual ->
        "producer-identity: the producer recorded as "
            <> hexText recorded
            <> " has a body whose hash is "
            <> hexText actual
    BundleDuplicateProducer identity ->
        "duplicate-producer: the producer "
            <> hexText identity
            <> " is carried twice"
    BundleConflictingProducer identity withTarget ->
        "conflicting-producer: the identity "
            <> hexText identity
            <> if withTarget
                then " is recorded for a producer and is a signing target's"
                else " is recorded for producers with different bytes"
    BundleMissingProducer target ref position ->
        "missing-producer: "
            <> referenceLine target ref position
            <> ", and neither an earlier transaction of the bundle nor a"
            <> " producer made it"
    BundleForwardDependency target ref position ->
        "forward-dependency: "
            <> referenceLine target ref position
            <> ", made by a transaction at the same or a later place"
            <> " in the bundle"
    BundleOutputIndex target ref position ->
        "output-index: "
            <> referenceLine target ref position
            <> ", and that index is not an output of the transaction"
            <> " that made it"
    BundleCollateralReturn target ref position ->
        "collateral-return: "
            <> referenceLine target ref position
            <> ", and that index is the collateral return of the"
            <> " transaction that made it, which is no output a later"
            <> " transaction can use"
    BundleExtraneousProducer identity ->
        "extraneous-producer: the producer "
            <> hexText identity
            <> " made no output that any transaction of the bundle uses"
    BundleTransactionNetwork declared identity place text found ->
        "transaction-network: the transaction "
            <> hexText identity
            <> " names "
            <> Text.unpack text
            <> " as "
            <> placeText place
            <> ", which is "
            <> networkKind found
            <> declaredLine declared
    BundleSignerNetwork declared spelling found ->
        "signer-network: the signer "
            <> Text.unpack spelling
            <> " is "
            <> networkKind found
            <> declaredLine declared
  where
    boundText = maybe "none" show
    networkKind = \case
        Mainnet -> "mainnet"
        Testnet -> "a test network"
    declaredLine declared =
        ", and the bundle declares network magic "
            <> show declared
            <> ", "
            <> networkKind (networkOfMagic declared)
            <> "; an address tells mainnet from a test network only, not"
            <> " one test network from another"
    placeText = \case
        OutputPlace i -> "output " <> show i
        CollateralReturnPlace -> "the collateral return"
        WithdrawalPlace -> "the reward account of a withdrawal"
        NetworkFieldPlace -> "its network field"
        ResolvedInputPlace position (TxIn (TxId h) (TxIx n)) ->
            "the resolved "
                <> positionText position
                <> " "
                <> hexText (hashToBytes (extractHash h))
                <> "#"
                <> show n
    referenceLine target (TxIn (TxId h) (TxIx n)) position =
        "the transaction "
            <> hexText target
            <> " has the "
            <> positionText position
            <> " "
            <> hexText (hashToBytes (extractHash h))
            <> "#"
            <> show n
    positionText = \case
        Spending -> "spending input"
        Collateral -> "collateral input"
        Reference -> "reference input"

{- | The version of a bundle without producers, which this codec writes
for one and reads. A bundle carrying a version this codec does not read is
refused by name.
-}
bundleVersion :: Word
bundleVersion = 1

{- | The version of a bundle that carries producers, which this codec writes
for one and reads.
-}
bundleVersionWithProducers :: Word
bundleVersionWithProducers = 2

{- | The hash of a transaction's body, as the ledger computes a
transaction id: the identity a bundle records.
-}
bodyIdentity :: Tx TopTx ConwayEra -> ByteString
bodyIdentity tx = hashToBytes (extractHash h)
  where
    TxId h = txIdTx tx

-- | The body's validity upper bound, read as the deadline it is.
bodyDeadline :: Tx TopTx ConwayEra -> Maybe Word64
bodyDeadline tx = case tx ^. bodyTxL . vldtTxBodyL of
    ValidityInterval _ (SJust (SlotNo n)) -> Just n
    ValidityInterval _ SNothing -> Nothing

{- | The producer a chain read gives: the transaction as its block holds
it, put together from the body bytes, the witness set bytes, the
validity flag and the auxiliary data bytes, in the order of the
transaction's encoding. The body bytes are kept exactly, so that the
identity is the hash the chain knows. A transaction the block lists as
invalid produced none of its outputs and is refused.
-}
producerOfMaterial
    :: ByteString
    -- ^ the body, as the chain holds it
    -> ByteString
    -- ^ the witness set
    -> Bool
    -- ^ whether the block lists the transaction as valid
    -> Maybe ByteString
    -- ^ the auxiliary data, when there is some
    -> Either Text Producer
producerOfMaterial body witnesses valid auxiliary = do
    unless valid $
        Left
            "the chain lists the transaction as invalid, so it produced no output"
    let whole =
            BS.concat
                [ BS.singleton 0x84
                , body
                , witnesses
                , BS.singleton 0xf5
                , fromMaybe (BS.singleton 0xf6) auxiliary
                ]
        envelope =
            TextEnvelope
                { envelopeType = "Tx ConwayEra"
                , envelopeDescription = "Ledger Cddl Format"
                , envelopeCborHex = Text.pack (hexText whole)
                }
    tx <-
        first
            ( const
                "the chain's transaction does not decode as a Conway transaction"
            )
            (decodeTransactionEnvelope envelope)
    pure
        Producer
            { producerIdentity = bodyIdentity tx
            , producerEnvelope = envelope
            }

{- | The JSON bytes of a bundle: version, command, network magic, state
token, signers and transactions in submission order. Deterministic: the
same bundle encodes to the same bytes.
-}
encodeBundle :: Bundle -> ByteString
encodeBundle bundle = BSL.toStrict (encode (bundleValue bundle))
  where
    bundleValue b =
        object
            ( [ "version"
                    .= maybe
                        bundleVersion
                        (const bundleVersionWithProducers)
                        (bundleProducers b)
              , "command" .= bundleCommand b
              , "networkMagic" .= bundleNetworkMagic b
              , "stateToken" .= bundleStateToken b
              , "signers" .= toList (bundleSigners b)
              , "transactions" .= map txValue (toList (bundleTransactions b))
              ]
                <> [ "producers" .= map producerValue producers
                   | Just producers <- [bundleProducers b]
                   ]
            )
    txValue tx =
        object
            [ "identity" .= Text.pack (hexText (bundleTxIdentity tx))
            , "envelope" .= envelopeValue (bundleTxEnvelope tx)
            , "deadline" .= bundleTxDeadline tx
            , "effects" .= bundleTxEffects tx
            ]
    producerValue producer =
        object
            [ "identity" .= Text.pack (hexText (producerIdentity producer))
            , "envelope" .= envelopeValue (producerEnvelope producer)
            ]
    envelopeValue envelope =
        object
            [ "type" .= envelopeType envelope
            , "description" .= envelopeDescription envelope
            , "cborHex" .= envelopeCborHex envelope
            ]

{- | A bundle read back from its JSON bytes, or the named refusal: an
unknown version, a missing or malformed field, an envelope of the wrong
type. The transactions are not decoded here; the offline checks own the
undecodable-envelope refusal.
-}
decodeBundle :: ByteString -> Either BundleRefusal Bundle
decodeBundle bytes = do
    value <-
        first
            (const (BundleField "bundle" "is not JSON"))
            (eitherDecodeStrict bytes)
    fields <- case value of
        Object o -> Right o
        _ -> Left (BundleField "bundle" "is not a JSON object")
    version <- numberField "version" fields
    unless (version `elem` [bundleVersion, bundleVersionWithProducers]) $
        Left (BundleUnknownVersion version)
    command <- textField "command" fields
    magic <- numberField "networkMagic" fields
    stateToken <- case fieldOf "stateToken" fields of
        Nothing -> Right Nothing
        Just Null -> Right Nothing
        Just (String t) -> Right (Just t)
        Just _ -> Left (BundleField "stateToken" "is not text or null")
    signers <- signersOf fields
    transactions <- transactionsOf fields
    producers <-
        if version == bundleVersionWithProducers
            then Just <$> producersOf fields
            else Right Nothing
    pure
        Bundle
            { bundleCommand = command
            , bundleNetworkMagic = magic
            , bundleStateToken = stateToken
            , bundleSigners = signers
            , bundleTransactions = transactions
            , bundleProducers = producers
            }

{- | Every failed offline check, in the order of the checks: envelopes
that do not decode, identities that are not the body's hash, deadlines
that are not the body's validity upper bound, identities recorded for
two transactions, required key hashes no signer address covers, the
resolution of a version 2 bundle, then every address of a transaction (a
resolved input is judged even when another reference of the bundle fails
to resolve) and every signer address that names the other kind of network
than the declared magic (an address tells mainnet from a test network,
never one test network from another); within a check, in bundle order. A transaction whose envelope does not
decode is judged by no further check but the distinct identities.
-}
bundleRefusals :: Bundle -> [BundleRefusal]
bundleRefusals bundle =
    undecodable
        <> identities
        <> deadlines
        <> duplicates
        <> uncovered
        <> either toList (const []) resolution
        <> transactionNetwork
        <> signerNetwork
  where
    resolution = resolveBundle bundle
    resolved = resolvedSoFar bundle
    declared = bundleNetworkMagic bundle
    home = networkOfMagic declared
    transactions = toList (bundleTransactions bundle)
    entries =
        [ (tx, decodeTransactionEnvelope (bundleTxEnvelope tx))
        | tx <- transactions
        ]
    decoded = [(tx, body) | (tx, Right body) <- entries]
    undecodable =
        [ BundleEnvelopeUndecodable (hexText (bundleTxIdentity tx))
        | (tx, Left _) <- entries
        ]
    identities =
        [ BundleIdentityMismatch (bundleTxIdentity tx) actual
        | (tx, body) <- decoded
        , let actual = bodyIdentity body
        , actual /= bundleTxIdentity tx
        ]
    deadlines =
        [ BundleDeadlineMismatch
            (bundleTxDeadline tx)
            actual
            (bundleTxIdentity tx)
        | (tx, body) <- decoded
        , let actual = bodyDeadline body
        , actual /= bundleTxDeadline tx
        ]
    duplicates =
        BundleDuplicateIdentity
            <$> repeated (map bundleTxIdentity transactions)
    covered = signerKeyHashes (bundleSigners bundle)
    uncovered =
        [ BundleSignerNotCovered required (bundleTxIdentity tx)
        | (tx, body) <- decoded
        , hash <- toList (body ^. bodyTxL . reqSignerHashesTxBodyL)
        , let required = hashToBytes (unKeyHash hash)
        , required `notElem` covered
        ]
    transactionNetwork =
        [ BundleTransactionNetwork
            declared
            (bundleTxIdentity tx)
            place
            text
            found
        | (tx, body) <- decoded
        , (place, text, found) <-
            addressesOf
                (resolvedOutputs resolved (bundleTxIdentity tx))
                body
        , found /= home
        ]
    signerNetwork =
        [ BundleSignerNetwork declared spelling found
        | spelling <- toList (bundleSigners bundle)
        , Right address <- [addressOfText "signers" spelling]
        , let found = getNetwork address
        , found /= home
        ]

{- | Every address a transaction carries whose network the declared magic
must agree with, where it sits, as text, and the network it names: the
outputs, the collateral return, the reward accounts of the withdrawals, the
body's network field when set and the resolved inputs (outputs resolved
for the transaction, by position).
-}
addressesOf
    :: Map.Map TxIn (TxOut ConwayEra)
    -> Tx TopTx ConwayEra
    -> [(AddressPlace, Text, Network)]
addressesOf resolved tx =
    [ (OutputPlace i, addressText a, getNetwork a)
    | (i, out) <- zip [0 ..] (toList (body ^. outputsTxBodyL))
    , let a = out ^. addrTxOutL
    ]
        <> [ (CollateralReturnPlace, addressText a, getNetwork a)
           | SJust out <- [body ^. collateralReturnTxBodyL]
           , let a = out ^. addrTxOutL
           ]
        <> [ (WithdrawalPlace, accountText account, accountNetwork)
           | account@(AccountAddress accountNetwork _) <-
                Map.keys (unWithdrawals (body ^. withdrawalsTxBodyL))
           ]
        <> [ (NetworkFieldPlace, networkName field, field)
           | SJust field <- [body ^. networkIdTxBodyL]
           ]
        <> [ (ResolvedInputPlace position ref, addressText a, getNetwork a)
           | (position, refs) <-
                [ (Spending, body ^. inputsTxBodyL)
                , (Collateral, body ^. collateralInputsTxBodyL)
                , (Reference, body ^. referenceInputsTxBodyL)
                ]
           , ref <- toList refs
           , Just out <- [Map.lookup ref resolved]
           , let a = out ^. addrTxOutL
           ]
  where
    body = tx ^. bodyTxL
    networkName = \case
        Mainnet -> "mainnet"
        Testnet -> "testnet"

{- | The sentence that says the network magic a command was told is not the
one the bundle is built for: the magic told, then the bundle's.
-}
networkMagicMismatch :: Word32 -> Word32 -> String
networkMagicMismatch given declared =
    "the network magic is "
        <> show given
        <> " and the bundle is built for network magic "
        <> show declared

{- | Whether a refusal is one of the two that say an address is of the other
network than the bundle declares.
-}
isNetworkRefusal :: BundleRefusal -> Bool
isNetworkRefusal = \case
    BundleTransactionNetwork{} -> True
    BundleSignerNetwork{} -> True
    _ -> False

-- | The first refusal of 'bundleRefusals', or nothing when all checks pass.
checkBundle :: Bundle -> Either BundleRefusal ()
checkBundle bundle = case bundleRefusals bundle of
    [] -> Right ()
    refusal : _ -> Left refusal

{- | The identities that occur more than once, each once, in the order
their first repeat appears.
-}
repeated :: [ByteString] -> [ByteString]
repeated = reverse . fst . foldl' step ([], Set.empty)
  where
    step (reported, seen) identity
        | identity `Set.member` seen && identity `notElem` reported =
            (identity : reported, seen)
        | otherwise = (reported, Set.insert identity seen)

-- | The payment key hashes of the signers' addresses, as bytes.
signerKeyHashes :: NonEmpty Text -> [ByteString]
signerKeyHashes = mapMaybe signerKeyHash . toList

{- | The places of a payment key hash in the signer list, counted from 1.
An entry that is no key address keeps its place and matches no key.
-}
signerPlaces :: NonEmpty Text -> ByteString -> [Int]
signerPlaces signers keyHash =
    [ place
    | (place, spelling) <- zip [1 ..] (toList signers)
    , signerKeyHash spelling == Just keyHash
    ]

-- | The payment key hash of a signer's address, when it is a key address.
signerKeyHash :: Text -> Maybe ByteString
signerKeyHash spelling = case addressOfText "signers" spelling of
    Right (Addr _ (KeyHashObj hash) _) ->
        Just (hashToBytes (unKeyHash hash))
    _ -> Nothing

-- | A signer's address, or the field refusal for its spelling.
addressOfText :: String -> Text -> Either BundleRefusal Addr
addressOfText fieldName spelling = do
    (_, dataPart) <- first (const refused) (Bech32.decodeLenient spelling)
    bytes <- maybe (Left refused) Right (Bech32.dataPartToBytes dataPart)
    first (const refused) (decodeAddrEither bytes)
  where
    refused =
        BundleField
            fieldName
            ("is not a bech32 address: " <> show (Text.unpack spelling))

-- * Field readers over the codec's own JSON

-- | A field of an object, in the codec's spelling.
fieldOf :: String -> KeyMap Value -> Maybe Value
fieldOf name = KeyMap.lookup (fromString name)

-- | A text field, refusing by name when missing or not text.
textField :: String -> KeyMap Value -> Either BundleRefusal Text
textField name fields = case fieldOf name fields of
    Nothing -> Left (BundleField name "is missing")
    Just (String t) -> Right t
    Just _ -> Left (BundleField name "is not text")

-- | A number field, read at the width given.
numberField
    :: forall w
     . (FromJSON w)
    => String
    -> KeyMap Value
    -> Either BundleRefusal w
numberField name fields = case fieldOf name fields of
    Nothing -> Left (BundleField name "is missing")
    Just v -> case fromJSON v of
        Success w -> Right w
        Error _ -> Left (BundleField name "is not a number")

-- | A deadline: a number of slots, or nothing.
deadlineOf :: KeyMap Value -> Either BundleRefusal (Maybe Word64)
deadlineOf fields = case fieldOf "deadline" fields of
    Nothing -> Left (BundleField "deadline" "is missing")
    Just Null -> Right Nothing
    Just (Number _) -> Just <$> numberField "deadline" fields
    Just _ -> Left (BundleField "deadline" "is not a slot number or null")

-- | The signers list: non-empty, every entry a bech32 address.
signersOf :: KeyMap Value -> Either BundleRefusal (NonEmpty Text)
signersOf fields = case fieldOf "signers" fields of
    Nothing -> Left (BundleField "signers" "is missing")
    Just (Array entries) -> do
        spellings <- traverse asAddress (toList entries)
        nonEmpty "signers" spellings
    Just _ -> Left (BundleField "signers" "is not a list")
  where
    asAddress = \case
        String t -> t <$ addressOfText "signers" t
        _ -> Left (BundleField "signers" "is not text")

-- | The transaction list: non-empty, every entry a bundle transaction.
transactionsOf
    :: KeyMap Value -> Either BundleRefusal (NonEmpty BundleTransaction)
transactionsOf fields = case fieldOf "transactions" fields of
    Nothing -> Left (BundleField "transactions" "is missing")
    Just (Array entries) -> do
        transactions <- traverse asTransaction (toList entries)
        nonEmpty "transactions" transactions
    Just _ -> Left (BundleField "transactions" "is not a list")

-- | The producers list of a version 2 bundle: required, possibly empty.
producersOf :: KeyMap Value -> Either BundleRefusal [Producer]
producersOf fields = case fieldOf "producers" fields of
    Nothing -> Left (BundleField "producers" "is missing")
    Just (Array entries) -> traverse asProducer (toList entries)
    Just _ -> Left (BundleField "producers" "is not a list")

-- | One producer: its recorded identity and its envelope, not yet judged.
asProducer :: Value -> Either BundleRefusal Producer
asProducer = \case
    Object o -> do
        identity <- identityOf o
        value <-
            maybe
                (Left (BundleField "envelope" "is missing"))
                Right
                (fieldOf "envelope" o)
        envelope <- first envelopeRefusalOf (textEnvelopeOf value)
        pure (Producer identity envelope)
    _ -> Left (BundleField "producers" "is not a JSON object")
  where
    envelopeRefusalOf = \case
        EnvelopeField name why -> BundleField name why
        EnvelopeWrongType found -> BundleEnvelopeWrongType found

nonEmpty :: String -> [a] -> Either BundleRefusal (NonEmpty a)
nonEmpty name = \case
    [] -> Left (BundleField name "is empty")
    one : more -> Right (one :| more)

-- | One transaction, as the codec reads it.
asTransaction :: Value -> Either BundleRefusal BundleTransaction
asTransaction = \case
    Object o -> do
        identity <- identityOf o
        envelope <- envelopeOf o
        deadline <- deadlineOf o
        effects <- effectsOf o
        pure
            BundleTransaction
                { bundleTxIdentity = identity
                , bundleTxEnvelope = envelope
                , bundleTxDeadline = deadline
                , bundleTxEffects = effects
                }
    _ -> Left (BundleField "transactions" "is not a JSON object")

-- | The recorded identity: 64 hex digits, 32 bytes.
identityOf :: KeyMap Value -> Either BundleRefusal ByteString
identityOf fields = do
    spelling <- textField "identity" fields
    bytes <-
        first
            (const (BundleField "identity" "is not 64 hex digits"))
            (decodeHexText spelling)
    if BS.length bytes == 32
        then Right bytes
        else Left (BundleField "identity" "is not 32 bytes")

-- | The transaction's envelope, its type accepted from either label.
envelopeOf :: KeyMap Value -> Either BundleRefusal TextEnvelope
envelopeOf fields = do
    value <-
        maybe
            (Left (BundleField "envelope" "is missing"))
            Right
            (fieldOf "envelope" fields)
    envelope <- first bundleRefusalOf (textEnvelopeOf value)
    unless (envelopeType envelope `elem` acceptedTransactionEnvelopeTypes) $
        Left (BundleEnvelopeWrongType (envelopeType envelope))
    envelope
        <$ first
            (const (BundleField "envelope.cborHex" "is not hex"))
            (decodeHexText (envelopeCborHex envelope))
  where
    bundleRefusalOf = \case
        EnvelopeField name why -> BundleField name why
        EnvelopeWrongType found -> BundleEnvelopeWrongType found

-- | The effects: single-line texts.
effectsOf :: KeyMap Value -> Either BundleRefusal [Text]
effectsOf fields = case fieldOf "effects" fields of
    Nothing -> Left (BundleField "effects" "is missing")
    Just (Array entries) -> traverse effect (toList entries)
    Just _ -> Left (BundleField "effects" "is not a list")
  where
    effect = \case
        String t
            | Text.any (\c -> c == '\n' || c == '\r') t ->
                Left (BundleField "effects" "carries a line break")
            | otherwise -> Right t
        _ -> Left (BundleField "effects" "is not text")

{- | The blake2b-256 hash of the bytes of a bundle file, exactly as the file
holds them: a receipt names the bundle it is of by this.
-}
bundleBytesHash :: ByteString -> ByteString
bundleBytesHash = hashToBytes . hashWith @Blake2b_256 id
