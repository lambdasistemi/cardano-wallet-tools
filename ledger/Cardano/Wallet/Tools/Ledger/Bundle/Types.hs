{- |
Module      : Cardano.Wallet.Tools.Ledger.Bundle.Types
Description : The types of a bundle and of the refusals of its offline checks
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The data a bundle is made of and the named refusals its offline checks
report. They live apart from the codec and the checks so that the
resolution of a bundle's references, which the checks call, can name
them. "Cardano.Wallet.Tools.Ledger.Bundle" re-exports everything here.
Pure.
-}
module Cardano.Wallet.Tools.Ledger.Bundle.Types
    ( Bundle (..)
    , BundleTransaction (..)
    , Producer (..)
    , Position (..)
    , AddressPlace (..)
    , BundleRefusal (..)
    ) where

import Cardano.Ledger.BaseTypes (Network)
import Cardano.Ledger.TxIn (TxIn)
import Cardano.Wallet.Tools.Ledger.Envelope (TextEnvelope)
import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Word (Word32, Word64)

{- | One unsigned transaction of a bundle: its recorded identity, its
text envelope, its recorded deadline and the effects its writer claims.
The identity and the deadline are the writer's statements about the
transaction; the offline checks prove them against it.
-}
data BundleTransaction = BundleTransaction
    { bundleTxIdentity :: ByteString
    -- ^ the 32 bytes of the body's hash, as the bundle records it
    , bundleTxEnvelope :: TextEnvelope
    -- ^ the transaction's text envelope
    , bundleTxDeadline :: Maybe Word64
    -- ^ the body's validity upper bound as a slot number, or nothing
    , bundleTxEffects :: [Text]
    -- ^ the writer's claims, each one line, shown and never trusted
    }
    deriving stock (Eq, Show)

{- | A transaction that produced an output a target of the bundle
references: the identity the bundle records for it and its text
envelope. Both are the writer's statements; the offline checks prove
the identity against the body.
-}
data Producer = Producer
    { producerIdentity :: ByteString
    -- ^ the 32 bytes of the body's hash, as the bundle records it
    , producerEnvelope :: TextEnvelope
    -- ^ the producing transaction's text envelope
    }
    deriving stock (Eq, Show)

{- | A bundle: the command name that wrote it, the network magic its
transactions are built for, an opaque state token the writer may set,
the addresses that must sign, and the transactions in submission
order.
-}
data Bundle = Bundle
    { bundleCommand :: Text
    -- ^ the command name that wrote the bundle
    , bundleNetworkMagic :: Word32
    -- ^ the network the transactions are built for
    , bundleStateToken :: Maybe Text
    -- ^ opaque, set by the caller and never interpreted
    , bundleSigners :: NonEmpty Text
    -- ^ the bech32 addresses that must sign
    , bundleTransactions :: NonEmpty BundleTransaction
    -- ^ the transactions in submission order
    , bundleProducers :: Maybe [Producer]
    -- ^ the transactions that produced the referenced outputs not produced
    -- inside the bundle: nothing for version 1, a list for version 2
    }
    deriving stock (Eq, Show)

{- | Where a signing target names a reference: as a spending input, as a
collateral input or as a reference input.
-}
data Position = Spending | Collateral | Reference
    deriving stock (Eq, Ord, Show, Enum, Bounded)

{- | Where in a transaction an address sits: an output by its index, the
collateral return, the reward account of a withdrawal, a resolved input of
a version 2 bundle by its position and reference, or the body's own
network field.
-}
data AddressPlace
    = OutputPlace Int
    | CollateralReturnPlace
    | WithdrawalPlace
    | ResolvedInputPlace Position TxIn
    | NetworkFieldPlace
    deriving stock (Eq, Show)

-- | Why a bundle was refused. None names a key or a passphrase.
data BundleRefusal
    = -- | the bundle's version, which this codec does not read
      BundleUnknownVersion Word
    | -- | a field of the bundle, and what is wrong with it
      BundleField String String
    | -- | an envelope whose type is not one of the accepted ones,
      -- naming the type it carries
      BundleEnvelopeWrongType Text
    | -- | an envelope whose CBOR is not a decodable Conway transaction,
      -- naming the identity it is recorded under, in hex
      BundleEnvelopeUndecodable String
    | -- | a recorded identity that is not the hash of the transaction's
      -- body, carrying the recorded and the actual hash
      BundleIdentityMismatch ByteString ByteString
    | -- | a recorded deadline that is not the body's validity upper
      -- bound, carrying the recorded and the actual bound and the recorded
      -- identity
      BundleDeadlineMismatch (Maybe Word64) (Maybe Word64) ByteString
    | -- | an identity recorded for two transactions
      BundleDuplicateIdentity ByteString
    | -- | a key hash a body requires and no signer address covers,
      -- carrying the key hash and the recorded identity
      BundleSignerNotCovered ByteString ByteString
    | -- | a producer whose envelope is not a text envelope of a complete
      -- Conway transaction, carrying the identity it is recorded under
      BundleProducerEnvelope ByteString
    | -- | a producer whose recorded identity is not the hash of its body's
      -- original bytes, carrying the recorded and the actual hash
      BundleProducerIdentity ByteString ByteString
    | -- | a producer carried twice in identical entries, carrying its
      -- identity
      BundleDuplicateProducer ByteString
    | -- | an identity recorded for two producers with different bytes, or
      -- for a producer and a signing target; carrying the identity and
      -- whether the other is a signing target
      BundleConflictingProducer ByteString Bool
    | -- | a reference no earlier signing target and no producer made,
      -- carrying the referencing target's identity, the reference and its
      -- position
      BundleMissingProducer ByteString TxIn Position
    | -- | a reference to a signing target at the same or a later place,
      -- carrying the same
      BundleForwardDependency ByteString TxIn Position
    | -- | a reference whose index is no output of its transaction,
      -- carrying the same
      BundleOutputIndex ByteString TxIn Position
    | -- | a reference to the collateral-return position of a transaction,
      -- carrying the same
      BundleCollateralReturn ByteString TxIn Position
    | -- | a producer no reference resolves against, carrying its
      -- identity
      BundleExtraneousProducer ByteString
    | -- | an address of a transaction on the other kind of network than the
      -- declared magic names, carrying the magic, the recorded identity,
      -- where the address sits, the address as text (or the value of the
      -- body's network field) and the network the address names
      BundleTransactionNetwork Word32 ByteString AddressPlace Text Network
    | -- | a signer address on the other kind of network than the declared
      -- magic names, carrying the magic, the address as the bundle writes it
      -- and the network the address names
      BundleSignerNetwork Word32 Text Network
    deriving stock (Eq, Show)
