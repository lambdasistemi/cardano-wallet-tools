{- |
Module      : Support.Send
Description : A wallet on a fake chain, and the means to run @send@ against it
License     : Apache-2.0

The specs of @send@ run the command the way the tree runs it: the
command line is read by the tree, and the command runs in this process
against the fake chain of "Support.Chain" behind the chain backend. The
wallet is the fixed key of the ledger support, kept as a plaintext key
file and as a vault in a scratch directory; its outputs are on the fake
chain at its address.

What a spec expects is taken from the ledger and from the library of
the slice before it: the payment the library builds for the wallet's
outputs and the recipients, under protocol parameters written here
from the ledger's own types. The command must put on the chain what
that payment is, and show what its summary says.
-}
module Support.Send
    ( -- * The world
      World (..)
    , withWorld
    , worldOutputs
    , defaultHoldings

      -- * Running @send@
    , Result
    , sendLine
    , runTree
    , runTreeWith
    , runTreeSeen
    , runTreeCounting
    , runTreeWaiting
    , runTreeLimited
    , runTreeTerminal
    , providerArguments

      -- * What a payment is expected to be
    , Ask (..)
    , ask
    , asked
    , recipientText
    , expectedPayment
    , expectedBody
    , assetText
    , adaText
    , sentTransactions
    , walletBytes
    , mainnetAddress

      -- * Observing a run
    , eventsOf
    , addressReads
    , parameterReads
    , submissions
    ) where

import Cardano.Crypto.DSIGN
    ( deriveVerKeyDSIGN
    , rawSerialiseSignKeyDSIGN
    )
import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Address (Addr (..), serialiseAddr)
import Cardano.Ledger.Api.Tx (bodyTxL)
import Cardano.Ledger.Api.Tx.Body (TxBody)
import Cardano.Ledger.Api.Tx.Out (TxOut)
import Cardano.Ledger.BaseTypes (Network (Mainnet))
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (TopTx)
import Cardano.Ledger.Credential
    ( Credential (..)
    , StakeReference (..)
    )
import Cardano.Ledger.Hashes (ScriptHash (..))
import Cardano.Ledger.Keys (VKey (..), hashKey)
import Cardano.Ledger.Mary.Value
    ( AssetName (..)
    , MaryValue (..)
    , MultiAsset (..)
    , PolicyID (..)
    )
import Cardano.Ledger.TxIn (TxIn)
import Cardano.Wallet.Tools.Ledger.Payment
    ( Payment (..)
    , PaymentRefusal
    , Recipient (..)
    , buildPayment
    )
import Cardano.Wallet.Tools.Sign (Signer (..))
import Cardano.Wallet.Tools.Vault.Payload (signerFromKey)
import Cardano.Wallet.Tools.Wallet
    ( Waiting
    , WalletCommand
    , defaultWalletMount
    , runWallet
    , runWalletSigning
    , runWalletWaiting
    )
import Codec.Binary.Bech32 qualified as Bech32
import Control.Monad (unless)
import Data.Aeson (encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BSL
import Data.ByteString.Short qualified as SBS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Lens.Micro ((^.))
import Support.Chain
import Support.Ledger
    ( fixedKey
    , strangerKey
    , txFromCbor
    )
import Support.Offline (sendPassphrase)
import Support.Payment
    ( maryValue
    , outputAt
    , renderAddress
    , testParams
    , tokenKey
    , walletAddress
    , walletOutput
    )
import Support.Vault (withTempDir)
import Support.Wallet
    ( Program (..)
    , Run (..)
    , invokeWith
    , parseWalletWith
    )
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec (expectationFailure)
import Text.Printf (printf)

-- | The wallet on its chain: the files it keeps and the chain it is on.
data World = World
    { worldDirectory :: FilePath
    , worldKeyFile :: FilePath
    -- ^ the plaintext signing key of the wallet
    , worldVault :: FilePath
    -- ^ the same key in a vault
    , worldPassphrase :: String
    -- ^ the passphrase of the vault
    , worldFake :: Fake
    , worldHoldings :: [MaryValue]
    -- ^ what the wallet's outputs hold, one output each, in order
    }

-- | The outputs of the wallet for what it holds, by reference.
worldOutputs :: [MaryValue] -> [(TxIn, TxOut ConwayEra)]
worldOutputs held =
    [(outputAt i, walletOutput v) | (i, v) <- zip [0 ..] held]

{- | A wallet of three outputs: plenty of ada alone, ada with ten of a
token, and little ada with seven of another.
-}
defaultHoldings :: [MaryValue]
defaultHoldings =
    [ maryValue 100000000 []
    , maryValue 50000000 [((0, 0), 10)]
    , maryValue 3000000 [((1, 1), 7)]
    ]

{- | The wallet's key as a file and as a vault, its outputs on a fake chain
that serves parameters, and every submission accepted at once.
-}
withWorld
    :: [MaryValue]
    -> (FakeSetup -> FakeSetup)
    -> (World -> IO a)
    -> IO a
withWorld held adjust action = withTempDir "send" $ \dir -> do
    let keyFile = dir </> "wallet.skey"
        vault = dir </> "wallet.age"
        secret = dir </> "passphrase"
        passphrase = sendPassphrase
    BSL.writeFile
        keyFile
        (encode (keyEnvelope (rawSerialiseSignKeyDSIGN fixedKey)))
    BS.writeFile secret (BC.pack (passphrase <> "\n"))
    sealed <-
        invokeWith
            Cwt
            secret
            [ "seal"
            , "--signing-key"
            , keyFile
            , "--out"
            , vault
            , "--passphrase-fd"
            , "3"
            , "--work-factor"
            , "10"
            ]
            ""
    unless (runExit sealed == ExitSuccess) $
        expectationFailure
            ("the wallet vault was not sealed: " <> show sealed)
    fake <-
        newFake . adjust $
            setup
                { fsAddressOutputs =
                    [(serialiseAddr walletAddress, worldOutputs held)]
                , fsParameters = Just walletParameters
                , fsPlans = replicate 8 (Accept 0)
                }
    action
        World
            { worldDirectory = dir
            , worldKeyFile = keyFile
            , worldVault = vault
            , worldPassphrase = passphrase
            , worldFake = fake
            , worldHoldings = held
            }
  where
    keyEnvelope seed =
        object
            [ "type" .= ("PaymentSigningKeyShelley_ed25519" :: String)
            , "description" .= ("Payment Signing Key" :: String)
            , "cborHex" .= ("5820" <> hexOf' seed)
            ]
    hexOf' = BC.unpack . B16.encode

-- | What a run left: status, standard output and standard error.
type Result = (ExitCode, String, String)

-- | The arguments that name the provider, on network 42, for a fake chain.
providerArguments :: [String]
providerArguments =
    ["--koios-url", koiosUrl, "--network-magic", "42"]

{- | The command line of a send: the recipients, the signing key file of
the world, the provider; the extra arguments after them.
-}
sendLine :: World -> [String] -> [String] -> [String]
sendLine world recipients extra =
    ["send"]
        <> concat [["--to", r] | r <- recipients]
        <> ["--signing-key", worldKeyFile world]
        <> providerArguments
        <> extra

{- | Read the arguments with the tree and run the command it names in this
process against the world's fake chain, both standard streams captured.
A command line the tree does not read fails the spec.
-}
runTree :: World -> [String] -> IO Result
runTree world = runTreeWith world []

-- | The same, with variables in the environment the tree is read with.
runTreeWith :: World -> [(String, String)] -> [String] -> IO Result
runTreeWith world environment args =
    parseWalletWith environment args >>= \case
        Left refusal -> do
            expectationFailure
                ("the tree does not read " <> unwords args <> ": " <> show refusal)
            error "unreachable"
        Right command -> runCommand world command

{- | The same, with the signer of the command counting the signatures it is
asked for: what the run left, and how many.
-}
runTreeCounting :: World -> [String] -> IO (Result, Int)
runTreeCounting world args =
    parseWalletWith [] args >>= \case
        Left refusal -> do
            expectationFailure
                ("the tree does not read " <> unwords args <> ": " <> show refusal)
            error "unreachable"
        Right command -> do
            signatures <- newIORef (0 :: Int)
            let counting key =
                    Signer $ \body ->
                        modifyIORef' signatures (+ 1)
                            >> signTxBody (signerFromKey key) body
            result <-
                capture
                    ( runWalletSigning
                        counting
                        defaultWalletMount
                        (fakeBackend (worldFake world))
                        command
                    )
            (,) result <$> readIORef signatures

{- | The same, the wait for the sent transaction taking its clock and its
sleep from the record given: a spec hands it a clock it moves itself.
-}
runTreeWaiting :: Waiting -> World -> [String] -> IO Result
runTreeWaiting waiting world args =
    parseWalletWith [] args >>= \case
        Left refusal -> do
            expectationFailure
                ("the tree does not read " <> unwords args <> ": " <> show refusal)
            error "unreachable"
        Right command ->
            capture
                ( runWalletWaiting
                    waiting
                    signerFromKey
                    defaultWalletMount
                    (fakeBackend (worldFake world))
                    command
                )

runCommand :: World -> WalletCommand -> IO Result
runCommand world command =
    capture
        (runWallet defaultWalletMount (fakeBackend (worldFake world)) command)

-- * What a payment is expected to be

-- | What a recipient is asked to receive: an address and a value.
data Ask = Ask
    { askAddress :: Addr
    , askValue :: MaryValue
    }

-- | An ask of ada, in lovelace, and tokens by their test names.
ask :: Addr -> Integer -> [((Int, Int), Integer)] -> Ask
ask addr ada tokens = Ask addr (maryValue ada tokens)

-- | The ledger value of an ask.
asked :: Ask -> (Addr, MaryValue)
asked (Ask addr value) = (addr, value)

{- | The text of a @--to@ for an ask: the address, the ada in lovelace, and
each token as @+ QUANTITY POLICY.NAME@ with both in hex.
-}
recipientText :: Ask -> String
recipientText (Ask addr (MaryValue (Coin ada) (MultiAsset m))) =
    unwords $
        [T.unpack (renderAddress addr), show ada, "lovelace"]
            <> concat
                [ [ "+"
                  , show q
                  , hexOf (hashToBytes policy) <> "." <> hexOf (SBS.fromShort name)
                  ]
                | (PolicyID (ScriptHash policy), names) <- Map.toList m
                , (AssetName name, q) <- Map.toList names
                ]

-- | A token as the command line spells it: the policy and name, in hex.
assetText :: (Int, Int) -> String
assetText key = hexOf (hashToBytes policy) <> "." <> hexOf (SBS.fromShort name)
  where
    (PolicyID (ScriptHash policy), AssetName name) = tokenKey key

-- | Ada as a person reads it: whole ada, a point and six places.
adaText :: Integer -> String
adaText lovelace = printf "%d.%06d ada" whole part
  where
    (whole, part) = lovelace `divMod` 1000000

{- | The payment the library builds, under the ledger's own copy of the
parameters, for the wallet's holdings and the asks: what the command
must put on the chain.
-}
expectedPayment
    :: [MaryValue] -> [Ask] -> Either PaymentRefusal Payment
expectedPayment held asks =
    buildPayment
        testParams
        walletAddress
        (Map.fromList (worldOutputs held))
        [Recipient addr value | (addr, value) <- map asked asks]

-- | The body of the expected payment; the spec fails when none exists.
expectedBody :: [MaryValue] -> [Ask] -> IO (TxBody TopTx ConwayEra)
expectedBody held asks = case expectedPayment held asks of
    Right payment -> pure (paymentBody payment)
    Left refusal -> do
        expectationFailure ("the library builds no payment: " <> show refusal)
        error "unreachable"

-- | The bytes of the wallet's address, as the chain is asked about it.
walletBytes :: ByteString
walletBytes = serialiseAddr walletAddress

-- * Observing a run

-- | Every call the fake chain answered, oldest first.
eventsOf :: World -> IO [Event]
eventsOf = fakeEvents . worldFake

-- | The addresses the chain was asked the outputs of.
addressReads :: World -> IO [ByteString]
addressReads world = (\es -> [a | EvAddress a <- es]) <$> eventsOf world

-- | How many times the protocol parameters were read.
parameterReads :: World -> IO Int
parameterReads world = (\es -> length [() | EvParameters <- es]) <$> eventsOf world

-- | The identities of what was submitted, oldest first.
submissions :: World -> IO [ByteString]
submissions = sentIds . worldFake

-- | The body of every transaction the chain was given, oldest first.
sentTransactions :: World -> IO [TxBody TopTx ConwayEra]
sentTransactions world =
    map ((^. bodyTxL) . txFromCbor) <$> fakeSent (worldFake world)

hexOf :: ByteString -> String
hexOf = BC.unpack . B16.encode

{- | The same, for a run that cannot be observed afterwards because it ran in
another process: with what the chain was given, as the bytes of each
transaction.
-}
runTreeSeen
    :: World -> [(String, String)] -> [String] -> IO (Result, [ByteString])
runTreeSeen world environment args = do
    result <- runTreeWith world environment args
    sent <- fakeSent (worldFake world)
    pure (result, sent)

{- | The same on a terminal: standard error stays on the terminal, where the
person reads it, so it is not in the result; standard output is.
-}
runTreeTerminal
    :: World
    -> [(String, String)]
    -> [String]
    -> IO ((ExitCode, String), [ByteString])
runTreeTerminal world environment args =
    parseWalletWith environment args >>= \case
        Left refusal -> do
            expectationFailure
                ("the tree does not read " <> unwords args <> ": " <> show refusal)
            error "unreachable"
        Right command -> do
            result <-
                captureOut
                    ( runWallet
                        defaultWalletMount
                        (fakeBackend (worldFake world))
                        command
                    )
            sent <- fakeSent (worldFake world)
            pure (result, sent)

-- | An address of the main network, as text: the key of a stranger.
mainnetAddress :: String
mainnetAddress =
    T.unpack . either (error . show) id $ do
        prefix <- Bech32.humanReadablePartFromText "addr"
        pure
            ( Bech32.encodeLenient
                prefix
                (Bech32.dataPartFromBytes (serialiseAddr address))
            )
  where
    address =
        Addr
            Mainnet
            (KeyHashObj (hashKey (VKey (deriveVerKeyDSIGN strangerKey))))
            StakeRefNull

{- | The same with the size of every file this process may write limited to
nothing: a file can be created and no byte can be put in it, as on a disk
that is full.
-}
runTreeLimited :: World -> [String] -> IO Result
runTreeLimited world args =
    parseWalletWith [] args >>= \case
        Left refusal -> do
            expectationFailure
                ("the tree does not read " <> unwords args <> ": " <> show refusal)
            error "unreachable"
        Right command ->
            capture
                ( withNoFileWrites
                    ( runWallet
                        defaultWalletMount
                        (fakeBackend (worldFake world))
                        command
                    )
                )
