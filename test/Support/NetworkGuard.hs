{-# LANGUAGE LambdaCase #-}

{- |
Module      : Support.NetworkGuard
Description : Bundles whose addresses sit on a chosen network, and the refusal lines they must draw
License     : Apache-2.0

The specs of the network guard compare against values taken from a
producer, never typed beside an assertion: transactions are built by the
ledger with every address on the network of the declared magic, then one
place at a time is moved to the other network; the identity, the address
text and the reference text in an expected line come from the ledger's
own id, the ledger's address serialisation and a bech32 encoder. The kind
of network a magic names is restated here and does not call the library
under test.
-}
module Support.NetworkGuard
    ( -- * Networks
      mainnetMagic'
    , otherNetwork
    , homeOf
    , kindWords
    , testMagics

      -- * Transactions of one bundle, one place moved
    , Place (..)
    , RefPlace (..)
    , tipTransaction
    , versionOne
    , bundleOfTx
    , byronTransaction
    , versionTwo
    , versionTwoPartlyBroken
    , withSigners
    , signerText
    , signerOf
    , flippedSigner

      -- * The lines a refusal must carry
    , transactionLine
    , signerLine
    , outputRole
    , refRole
    , placeRole
    , placeAddress
    , refAddress

      -- * Files
    , writeBundle
    , withBundleDir
    , SignerVariant (..)
    , signerVariants
    ) where

import Cardano.Crypto.DSIGN
    ( Ed25519DSIGN
    , SignKeyDSIGN
    , deriveVerKeyDSIGN
    )
import Cardano.Ledger.Address
    ( AccountAddress (..)
    , AccountId (..)
    , Addr (..)
    , Withdrawals (..)
    , serialiseAccountAddress
    , serialiseAddr
    )
import Cardano.Ledger.Api.Tx (txIdTx)
import Cardano.Ledger.Api.Tx.Body
    ( ValidityInterval (..)
    , collateralInputsTxBodyL
    , collateralReturnTxBodyL
    , feeTxBodyL
    , inputsTxBodyL
    , mkBasicTxBody
    , networkIdTxBodyL
    , outputsTxBodyL
    , referenceInputsTxBodyL
    , vldtTxBodyL
    , withdrawalsTxBodyL
    )
import Cardano.Ledger.Api.Tx.Out (TxOut, mkBasicTxOut)
import Cardano.Ledger.BaseTypes
    ( Network (..)
    , SlotNo (..)
    , StrictMaybe (..)
    , TxIx (..)
    )
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Credential
    ( Credential (..)
    , StakeReference (..)
    )
import Cardano.Ledger.Keys (VKey (..), hashKey)
import Cardano.Ledger.Mary.Value (MaryValue (..))
import Cardano.Ledger.TxIn (TxIn (..))
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , Producer (..)
    , encodeBundle
    )
import Codec.Binary.Bech32 qualified as Bech32
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.List (isInfixOf, isSuffixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Sequence.Strict qualified as StrictSeq
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32)
import Lens.Micro ((&), (.~))
import Support.Ledger
    ( ConwayTx
    , ConwayTxBody
    , bundleTxOf
    , envelopeOfTx
    , fixedKey
    , funding
    , hexOf
    , identityOf
    , txInHex
    , txOf
    )
import Support.Offline (skeyEnvelope, writeVaultOf)
import Support.Rules (byronMainnetAddress)
import Support.Vault (withTempDir)
import Support.Wallet (Run (..))
import System.Directory (listDirectory)
import System.FilePath ((</>))

-- * Networks

{- | The magic of mainnet, restated: the address header tells mainnet
from a test network, and the magic this names is the only mainnet one.
-}
mainnetMagic' :: Word32
mainnetMagic' = 764824073

-- | The test magics the rows run on; two, so that one is not mistaken for the other.
testMagics :: [Word32]
testMagics = [42, 1]

-- | The network a magic names, for the oracle.
homeOf :: Word32 -> Network
homeOf magic
    | magic == mainnetMagic' = Mainnet
    | otherwise = Testnet

-- | The other kind of network.
otherNetwork :: Network -> Network
otherNetwork = \case
    Mainnet -> Testnet
    Testnet -> Mainnet

-- | How a refusal names a kind of network.
kindWords :: Network -> String
kindWords = \case
    Mainnet -> "mainnet"
    Testnet -> "a test network"

-- * Addresses

keyAddress :: Network -> SignKeyDSIGN Ed25519DSIGN -> Addr
keyAddress network key =
    Addr
        network
        (KeyHashObj (hashKey (VKey (deriveVerKeyDSIGN key))))
        StakeRefNull

-- | An address as bech32, with the prefix of its network.
addrBech32 :: Addr -> Text
addrBech32 address@(Addr network _ _) =
    encodeWith
        (case network of Mainnet -> "addr"; Testnet -> "addr_test")
        (serialiseAddr address)
addrBech32 _ = error "Support.NetworkGuard: a key address is expected"

rewardBech32 :: AccountAddress -> Text
rewardBech32 account@(AccountAddress network _) =
    encodeWith
        (case network of Mainnet -> "stake"; Testnet -> "stake_test")
        (serialiseAccountAddress account)

encodeWith :: Text -> BS.ByteString -> Text
encodeWith prefix bytes =
    either (error . ("Support.NetworkGuard: bech32: " <>) . show) id $ do
        hrp <- first show (Bech32.humanReadablePartFromText prefix)
        first show (Bech32.encode hrp (Bech32.dataPartFromBytes bytes))

rewardOn :: Network -> AccountAddress
rewardOn network =
    AccountAddress
        network
        (AccountId (KeyHashObj (hashKey (VKey (deriveVerKeyDSIGN fixedKey)))))

outputAt :: Network -> TxOut ConwayEra
outputAt network =
    mkBasicTxOut
        (keyAddress network fixedKey)
        (MaryValue (Coin 2_000_000_000) mempty)

-- * Transactions

-- | A place of a transaction an address sits at.
data Place
    = -- | the output at the index
      OutputAt Int
    | CollateralReturnAt
    | WithdrawalAt
    | NetworkFieldAt
    deriving stock (Eq, Show)

-- | A place of a version 2 target that a resolved input sits at.
data RefPlace = SpendingRef | CollateralRef | ReferenceRef
    deriving stock (Eq, Show, Enum, Bounded)

{- | A transaction every address of which is on the network given, but the
places listed, which are on the other network. Two outputs, a collateral
return, a withdrawal and the network field are all present, so that a
place moved is a place that was there.
-}
tipTransaction :: Network -> [Place] -> ConwayTx
tipTransaction home moved =
    txOf (base [funding 1] & shaped)
  where
    on place = if place `elem` moved then otherNetwork home else home
    shaped body =
        body
            & outputsTxBodyL
                .~ StrictSeq.fromList [outputAt (on (OutputAt i)) | i <- [0, 1]]
            & collateralReturnTxBodyL
                .~ SJust (outputAt (on CollateralReturnAt))
            & withdrawalsTxBodyL
                .~ Withdrawals
                    (Map.singleton (rewardOn (on WithdrawalAt)) (Coin 0))
            & networkIdTxBodyL .~ SJust (on NetworkFieldAt)

base :: [TxIn] -> ConwayTxBody
base spent =
    mkBasicTxBody
        & inputsTxBodyL .~ Set.fromList spent
        & feeTxBodyL .~ Coin 1_000_000
        & vldtTxBodyL .~ ValidityInterval SNothing (SJust (SlotNo 5000))

-- | The address (or field value) at a place, as a refusal spells it.
placeAddress :: Network -> Place -> String
placeAddress network = \case
    OutputAt _ -> T.unpack (addrBech32 (keyAddress network fixedKey))
    CollateralReturnAt -> T.unpack (addrBech32 (keyAddress network fixedKey))
    WithdrawalAt -> T.unpack (rewardBech32 (rewardOn network))
    NetworkFieldAt -> case network of
        Mainnet -> "mainnet"
        Testnet -> "testnet"

-- | The role a refusal gives a place.
placeRole :: Place -> String
placeRole = \case
    OutputAt i -> outputRole i
    CollateralReturnAt -> "the collateral return"
    WithdrawalAt -> "the reward account of a withdrawal"
    NetworkFieldAt -> "its network field"

outputRole :: Int -> String
outputRole i = "output " <> show i

{- | A version 1 bundle declaring the magic, signed for by the fixed key on
the network of the magic, whose one transaction has the places listed on
the other network.
-}
versionOne :: Word32 -> [Place] -> (Bundle, ConwayTx)
versionOne magic moved = (bundleOfTx magic tx, tx)
  where
    tx = tipTransaction (homeOf magic) moved

-- | A version 1 bundle of the transaction, signed for on the network of the magic.
bundleOfTx :: Word32 -> ConwayTx -> Bundle
bundleOfTx magic tx =
    Bundle
        { bundleCommand = "network guard"
        , bundleNetworkMagic = magic
        , bundleStateToken = Nothing
        , bundleSigners = signerText (homeOf magic) :| []
        , bundleTransactions = bundleTxOf tx [] :| []
        , bundleProducers = Nothing
        }

-- | A transaction whose only output is paid to a Byron address, which names mainnet.
byronTransaction :: ConwayTx
byronTransaction =
    txOf
        ( base [funding 1]
            & outputsTxBodyL
                .~ StrictSeq.singleton
                    ( mkBasicTxOut
                        byronMainnetAddress
                        (MaryValue (Coin 2_000_000_000) mempty)
                    )
        )

{- | The address of a resolved input a refusal names: where the
resolved output is, as the producer made it.
-}
refAddress :: Network -> String
refAddress network = T.unpack (addrBech32 (keyAddress network fixedKey))

-- | The role a refusal gives a resolved input at a place of the target.
refRole :: RefPlace -> TxIn -> String
refRole place ref =
    "the resolved "
        <> ( case place of
                SpendingRef -> "spending"
                CollateralRef -> "collateral"
                ReferenceRef -> "reference"
           )
        <> " input "
        <> refText ref

refText :: TxIn -> String
refText ref@(TxIn _ (TxIx n)) = txInHex ref <> "#" <> show n

{- | A version 2 bundle declaring the magic: one target that spends,
puts up as collateral and reads as reference the outputs 0, 1 and 2 of one
producer, whose outputs are all on the network of the magic but the one
at the place given, which is on the other network. Returns the bundle,
the target, the producer and the three references in the order spending,
collateral, reference.
-}
versionTwo
    :: Word32
    -> [RefPlace]
    -> (Bundle, ConwayTx, ConwayTx, [(RefPlace, TxIn)])
versionTwo magic moved = (bundle, target, producer, refs)
  where
    home = homeOf magic
    places = [SpendingRef, CollateralRef, ReferenceRef]
    producer =
        txOf
            ( base [funding 2]
                & outputsTxBodyL
                    .~ StrictSeq.fromList
                        [ outputAt (if p `elem` moved then otherNetwork home else home)
                        | p <- places
                        ]
            )
    refs =
        [ (p, TxIn (txIdTx producer) (TxIx i))
        | (p, i) <- zip places [0 ..]
        ]
    pick p = case [r | (q, r) <- refs, q == p] of
        r : _ -> r
        [] -> error "Support.NetworkGuard: no such place"
    target =
        txOf
            ( base [pick SpendingRef]
                & collateralInputsTxBodyL .~ Set.singleton (pick CollateralRef)
                & referenceInputsTxBodyL .~ Set.singleton (pick ReferenceRef)
                & outputsTxBodyL .~ StrictSeq.singleton (outputAt home)
            )
    bundle =
        Bundle
            { bundleCommand = "network guard"
            , bundleNetworkMagic = magic
            , bundleStateToken = Nothing
            , bundleSigners = signerText home :| []
            , bundleTransactions = bundleTxOf target [] :| []
            , bundleProducers =
                Just [Producer (identityOf producer) (envelopeOf producer)]
            }
    envelopeOf = envelopeOfTx

{- | A version 2 bundle whose target spends two outputs of one producer: the
output 0, which is on the other network than the magic's, and an index the
producer has no output at. Returns the bundle, the target and the reference
that resolves.
-}
versionTwoPartlyBroken :: Word32 -> (Bundle, ConwayTx, TxIn)
versionTwoPartlyBroken magic = (bundle, target, resolving)
  where
    home = homeOf magic
    producer =
        txOf
            ( base [funding 2]
                & outputsTxBodyL .~ StrictSeq.singleton (outputAt (otherNetwork home))
            )
    resolving = TxIn (txIdTx producer) (TxIx 0)
    outOfRange = TxIn (txIdTx producer) (TxIx 7)
    target =
        txOf
            ( base [resolving, outOfRange]
                & outputsTxBodyL .~ StrictSeq.singleton (outputAt home)
            )
    bundle =
        Bundle
            { bundleCommand = "network guard"
            , bundleNetworkMagic = magic
            , bundleStateToken = Nothing
            , bundleSigners = signerText home :| []
            , bundleTransactions = bundleTxOf target [] :| []
            , bundleProducers =
                Just [Producer (identityOf producer) (envelopeOfTx producer)]
            }

-- | A bundle's signers replaced.
withSigners :: NonEmpty Text -> Bundle -> Bundle
withSigners signers bundle = bundle{bundleSigners = signers}

-- | The signer address of the fixed key on a network.
signerText :: Network -> Text
signerText = signerOf fixedKey

-- | The signer address of a key on a network.
signerOf :: SignKeyDSIGN Ed25519DSIGN -> Network -> Text
signerOf key network = addrBech32 (keyAddress network key)

-- | The signer address of the fixed key on the other network than the magic's.
flippedSigner :: Word32 -> Text
flippedSigner = signerText . otherNetwork . homeOf

-- * The lines a refusal must carry

{- | The line the check of the transaction addresses writes, from values
the producers gave.
-}
transactionLine
    :: Word32
    -- ^ the declared magic
    -> ConwayTx
    -> String
    -- ^ the address, or the field value
    -> String
    -- ^ the role
    -> Network
    -- ^ the network the address is on
    -> String
transactionLine magic tx address role network =
    "transaction-network: the transaction "
        <> hexOf (identityOf tx)
        <> " names "
        <> address
        <> " as "
        <> role
        <> ", which is "
        <> kindWords network
        <> ", and the bundle declares network magic "
        <> show magic
        <> ", "
        <> kindWords (homeOf magic)
        <> limit

-- | The line the check of the signer addresses writes.
signerLine :: Word32 -> Text -> Network -> String
signerLine magic address network =
    "signer-network: the signer "
        <> T.unpack address
        <> " is "
        <> kindWords network
        <> ", and the bundle declares network magic "
        <> show magic
        <> ", "
        <> kindWords (homeOf magic)
        <> limit

limit :: String
limit =
    "; an address tells mainnet from a test network only, not one test network from another"

-- * Files

-- | A bundle as the bytes the codec writes, in a file.
writeBundle :: FilePath -> Bundle -> IO ()
writeBundle path = BS.writeFile path . encodeBundle

{- | A directory holding the bundle as @bundle.json@, a vault of the fixed
key as @fixed.age@ and its key file as @fixed.skey@.
-}
withBundleDir :: Bundle -> (FilePath -> IO a) -> IO a
withBundleDir bundle action = withTempDir "network-guard" $ \dir -> do
    writeBundle (dir </> "bundle.json") bundle
    writeVaultOf (dir </> "fixed.age") fixedKey
    BS.writeFile (dir </> "fixed.skey") (skeyEnvelope fixedKey)
    action dir

{- | A way to tell @sign@ which key to use, and how to see that the key
source was opened: every key source @sign@ can open has one, each set up so
that opening it leaves a mark on standard error or a witness on disk.
-}
data SignerVariant = SignerVariant
    { variantName :: String
    , variantArgs :: FilePath -> [String]
    -- ^ the signer arguments, given the directory of the bundle
    , variantOpened :: FilePath -> Run -> IO Bool
    -- ^ whether the run opened its key source, given the directory
    }

-- | Every key source of @sign@, each observed.
signerVariants :: [SignerVariant]
signerVariants =
    [ SignerVariant
        "a vault and a passphrase descriptor that is not there"
        ( \dir ->
            ["--signing-key-vault", dir </> "fixed.age", "--passphrase-fd", "900"]
        )
        (\_ run -> pure ("descriptor" `isInfixOf` runErr run))
    , SignerVariant
        "a vault that is not there"
        ( \dir ->
            [ "--signing-key-vault"
            , dir </> "no-such-vault.age"
            , "--passphrase-fd"
            , "900"
            ]
        )
        ( \_ run ->
            pure
                ( any
                    (`isInfixOf` runErr run)
                    ["no-such-vault.age", "descriptor"]
                )
        )
    , SignerVariant
        "a key file that is not there"
        (\dir -> ["--signing-key", dir </> "no-such.skey"])
        (\_ run -> pure ("no-such.skey" `isInfixOf` runErr run))
    , SignerVariant
        "a key file"
        (\dir -> ["--signing-key", dir </> "fixed.skey"])
        ( \dir run ->
            (|| "signing with key file" `isInfixOf` runErr run)
                . any (".witness" `isSuffixOf`)
                <$> listDirectory dir
        )
    ]
