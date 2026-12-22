{-# LANGUAGE DataKinds #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

{- |
Module      : Support.Chain
Description : A fake chain behind the wallet's chain backend, and the submit scenarios built on it
License     : Apache-2.0

The unit specs of @submit@ never touch a network: the chain backend is
a record of functions, and here it is a small chain kept in memory. It
holds the outputs a bundle's first transaction spends, the transactions
it has been given, and it answers the reads and the submissions the
haskell-lockness seam names, one call at a time, writing every call into
a log the specs read. What a spec asserts is taken from that log and from
the files the command wrote, never from the code under test.

The ledger objects are built by the ledger (identities, encodings), and
the hashes by an independent library.
-}
module Support.Chain
    ( -- * The fake chain
      Fake (..)
    , FakeSetup (..)
    , Plan (..)
    , Served (..)
    , InclusionFault (..)
    , ReadFailure (..)
    , readFailureReason
    , inclusionReadsAfterSend
    , Event (..)
    , Operation (..)
    , setup
    , unservedReason
    , newFake
    , walletParameters

      -- * Scenarios
    , Scenario (..)
    , withScenario
    , withScenarioOf
    , chainOf
    , fundedOutputs
    , writeBundleFile
    , writeWitnessFiles
    , witnessFor
    , submitArgs
    , koiosUrl

      -- * Running the command
    , runSubmit
    , runSubmitArgs
    , runSubmitWaiting
    , FakeClock (..)
    , newFakeClock
    , runSubmitWith
    , runSubmitOnTerminal
    , runSubmitOnTerminalWith
    , runSubmitUncaptured
    , capture
    , captureOut
    , withNoFileWrites
    , closeStandardError
    , restoringStandardError
    , sentIds

      -- * Oracles
    , blake2b256
    , bodySlice
    , idsOf
    , txBytes
    , setBundleMagic

      -- * Reading what a run printed
    , receiptOf
    , outcomesOf
    , receiptField
    , transactionField
    , idText
    ) where

import Cardano.Crypto.DSIGN (Ed25519DSIGN, SignKeyDSIGN)
import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Api.Tx (bodyTxL, txIdTx, witsTxL)
import Cardano.Ledger.Api.Tx.Body (inputsTxBodyL)
import Cardano.Ledger.Api.Tx.Out (TxOut)
import Cardano.Ledger.BaseTypes (TxIx (..))
import Cardano.Ledger.Binary (serialize')
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (eraProtVerHigh, extractHash)
import Cardano.Ledger.TxIn qualified as L
import Cardano.Wallet.Tools.Ledger.Bundle (Bundle (..), encodeBundle)
import Cardano.Wallet.Tools.Ledger.Envelope
    ( encodeTextEnvelope
    , witnessEnvelope
    )
import Cardano.Wallet.Tools.Sign (DetachedWitness (..))
import Cardano.Wallet.Tools.Vault.Payload (signerFromKey)
import Cardano.Wallet.Tools.Wallet
    ( ChainBackend (..)
    , Waiting (..)
    , WalletCommand (Submit)
    , WalletMount (..)
    , defaultWalletMount
    , runWallet
    , runWalletWaiting
    , unavailableChainBackend
    )
import Cardano.Wallet.Tools.Wallet.Command.Submit (runSubmitOn)
import Codec.CBOR.Decoding
    ( decodeListLenOrIndef
    , decodeWithByteSpan
    )
import Codec.CBOR.Read (deserialiseFromBytes)
import Codec.CBOR.Term (decodeTerm)
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (finally)
import Control.Monad (forever, unless, void, when)
import Crypto.Hash (Blake2b_256 (..), hashWith)
import Data.Aeson (Value (..), eitherDecodeStrict)
import Data.Aeson.Key (Key)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteArray qualified as BA
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BSL
import Data.Foldable (toList)
import Data.IORef
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32, Word64)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import Lens.Micro ((^.))
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Provider (..))
import Lockness.Submit
    ( SignedTransaction (..)
    , SubmitResult (..)
    , Submitter (..)
    )
import Support.Ledger
import Support.Offline (witnessVerifies)
import Support.Vault (withTempDir)
import Support.Wallet (parseWallet)
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode)
import System.FilePath ((</>))
import System.IO
    ( BufferMode (NoBuffering)
    , hClose
    , hFlush
    , hGetContents'
    , hSetBuffering
    , stderr
    , stdout
    )
import System.Posix.IO qualified as Posix
import System.Posix.Resource
    ( Resource (ResourceFileSize)
    , ResourceLimit (ResourceLimit)
    , ResourceLimits (..)
    , getResourceLimit
    , setResourceLimit
    )
import System.Posix.Signals
    ( Handler (Ignore)
    , installHandler
    , sigXFSZ
    )
import System.Process (createPipe)
import Test.Hspec (expectationFailure)

-- * The fake chain

-- | What the fake chain does with one submission, in the order they come.
data Plan
    = -- | accepted; the transaction is seen on the chain after this many
      -- questions about it, with as many confirmations as that number,
      -- and at least one
      Accept Int
    | -- | accepted, and never seen on the chain
      AcceptNeverLands
    | -- | refused by the node, with this answer
      Reject ByteString
    | -- | no verdict, with this reason; the transaction lands anyway or not
      Unknown Text Bool
    deriving stock (Eq, Show)

-- | What the provider says its network is.
data Served
    = Serves Word64
    | ServedUnavailable
    | ServedNotCovered
    deriving stock (Eq, Show)

-- | How the inclusion read goes wrong.
data InclusionFault
    = InclusionUnavailable
    | InclusionShort
    | -- | every inclusion read after the first submission blocks for ever
      InclusionBlocksAfterSend
    | -- | after the first submission, this many inclusion reads fail in
      -- this way, then they are answered as usual; none, and they all fail
      InclusionFailsAfterSend ReadFailure (Maybe Int)
    deriving stock (Eq, Show)

-- | How an inclusion read that fails fails.
data ReadFailure
    = -- | the provider refuses to answer
      ReadRefused
    | -- | the read throws an I/O error
      ReadThrows
    deriving stock (Eq, Show)

-- | One call the fake chain answered.
data Event
    = EvServed
    | EvTip
    | EvOutputs TxInput
    | -- | the outputs of an address, by the bytes of the address
      EvAddress ByteString
    | EvParameters
    | -- | the transactions asked for, by identity
      EvTransactions [ByteString]
    | EvInclusion [(ByteString, Bool)]
    | EvSubmit ByteString
    deriving stock (Eq, Show)

-- | How a fake chain starts.
data FakeSetup = FakeSetup
    { fsOutputs :: [(L.TxIn, TxOut ConwayEra)]
    -- ^ the outputs the chain holds
    , fsHeld :: [ByteString]
    -- ^ identities of transactions already on the chain
    , fsPlans :: [Plan]
    -- ^ the answers to the submissions, in order
    , fsServed :: Served
    , fsTip :: Word64
    , fsInclusionFault :: Maybe InclusionFault
    , fsSigners :: [ByteString]
    -- ^ the verification keys every submitted transaction must carry a
    -- witness of, verified over its identity; the chain refuses it otherwise
    , fsAddressOutputs :: [(ByteString, [(L.TxIn, TxOut ConwayEra)])]
    -- ^ the outputs the chain holds at an address, by the bytes of the
    -- address; they are also read by input
    , fsParameters :: Maybe ProtocolParameters
    -- ^ the protocol parameters the chain serves; none, and it cannot say
    , fsTransactions :: [ConwayTx]
    , fsTransactionsThrow :: Maybe String
    -- ^ when set, the transactions read throws this as an I/O error
    -- ^ the transactions the chain serves whole; none, and it serves no
    -- transactions read at all
    , fsClock :: IO Int
    -- ^ the time, in microseconds, the chain stamps each submission and
    -- each inclusion read with: the monotonic clock, or a clock a spec moves
    , fsBeforeAnswer :: Int -> IO ()
    -- ^ run by each inclusion read after the first submission, once it is
    -- stamped and before it is answered, told its number from 1: a spec moves
    -- its clock here, so the time passes while the read is under way
    , fsAfterSubmission :: Int -> IO ()
    -- ^ run after each submission is logged, told how many there are
    , fsMistagged :: [Operation]
    -- ^ the operations whose answers say they are for another network than
    -- the one asked: a mounted backend that contradicts itself
    }

-- | An operation whose answer a fake chain can tag with the wrong network.
data Operation = AboutServedNetwork | AboutOutputs | AboutParameters
    deriving stock (Eq, Show)

-- | A chain with nothing on it that serves network 42 and accepts at once.
setup :: FakeSetup
setup =
    FakeSetup
        { fsOutputs = []
        , fsHeld = []
        , fsPlans = []
        , fsServed = Serves 42
        , fsTip = 100
        , fsInclusionFault = Nothing
        , fsSigners = [verKeyBytes fixedKey]
        , fsAddressOutputs = []
        , fsParameters = Nothing
        , fsTransactions = []
        , fsTransactionsThrow = Nothing
        , fsMistagged = []
        , fsClock = monotonicMicroseconds
        , fsBeforeAnswer = const (pure ())
        , fsAfterSubmission = const (pure ())
        }

{- | Protocol parameters of the shape of a network, with the fee and
minimum-ada values the payment specs hold the command to: the ledger's
own copy of them is built in "Support.Payment", from the ledger's types,
and not from this record.
-}
walletParameters :: ProtocolParameters
walletParameters =
    ProtocolParameters
        { ppMinFeeA = 44
        , ppMinFeeB = 155381
        , ppMaxBlockBodySize = 90112
        , ppMaxTxSize = 16384
        , ppMaxBlockHeaderSize = 1100
        , ppKeyDeposit = 2000000
        , ppPoolDeposit = 500000000
        , ppMaxEpoch = 18
        , ppNOpt = 500
        , ppPoolPledgeInfluence = Ratio 3 10
        , ppExpansionRate = Ratio 3 1000
        , ppTreasuryGrowthRate = Ratio 1 5
        , ppMinPoolCost = 170000000
        , ppCoinsPerUtxoByte = 4310
        , ppCostModels = CostModels [1, 2] [3] [-4, 5]
        , ppExecutionPrices =
            ExecutionPrices (Ratio 577 10000) (Ratio 721 10000000)
        , ppMaxTxExUnits = ExUnits 14000000 10000000000
        , ppMaxBlockExUnits = ExUnits 62000000 20000000000
        , ppMaxValueSize = 5000
        , ppCollateralPercentage = 150
        , ppMaxCollateralInputs = 3
        , ppPoolVotingThresholds = PoolVotingThresholds two three two three two
        , ppDrepVotingThresholds =
            DrepVotingThresholds two three two three two three two three two three
        , ppMinCommitteeSize = 7
        , ppCommitteeTermLimit = 146
        , ppGovActionValidityPeriod = 6
        , ppGovActionDeposit = 100000000000
        , ppDrepDeposit = 500000000
        , ppDrepInactivityPeriod = 20
        , ppMinFeeRefScriptCostPerByte = Ratio 15 1
        , ppProtocolVersion = ProtocolVersion 10 0
        }
  where
    two = Ratio 2 3
    three = Ratio 3 5

-- | A fake chain, as the backend it is and the log it keeps.
data Fake = Fake
    { fakeBackend :: ChainBackend
    , fakeEvents :: IO [Event]
    -- ^ every call, oldest first
    , fakeSent :: IO [ByteString]
    -- ^ the transaction bytes of every submission, oldest first
    , fakeHeld :: IO [ByteString]
    -- ^ the identities the chain holds now
    , fakeSetPlans :: [Plan] -> IO ()
    -- ^ replace the answers to the submissions still to come
    , fakeSubmitTimes :: IO [Int]
    -- ^ when each submission came, by the clock of the chain
    , fakeReadTimes :: IO [Int]
    -- ^ when each inclusion read after the first submission came, by the
    -- same clock; those that failed too
    }

data World = World
    { wHeld :: Map ByteString Word64
    , wPending :: Map ByteString Int
    , wCounted :: Map ByteString Word64
    -- ^ the confirmations a transaction has once it is seen, when not 1
    , wPlans :: [Plan]
    , wEvents :: [Event]
    , wSent :: [ByteString]
    }

blockHash :: BlockHash
blockHash = BlockHash (BS.replicate 32 0xaa)

newFake :: FakeSetup -> IO Fake
newFake FakeSetup{..} = do
    ref <-
        newIORef
            World
                { wHeld = Map.fromList [(i, fsTip) | i <- fsHeld]
                , wPending = Map.empty
                , wCounted = Map.empty
                , wPlans = fsPlans
                , wEvents = []
                , wSent = []
                }
    failedReads <- newIORef (0 :: Int)
    submitClock <- newIORef ([] :: [Int])
    readClock <- newIORef ([] :: [Int])
    let outputs =
            Map.fromList
                [ (txInputOf reference, serialize' (eraProtVerHigh @ConwayEra) out)
                | (reference, out) <-
                    fsOutputs <> concatMap snd fsAddressOutputs
                ]
        tagged operation asked
            | operation `elem` fsMistagged =
                Network (case asked of Network n -> n + 1)
            | otherwise = asked
        record e = modifyIORef' ref (\w -> w{wEvents = e : wEvents w})
        base =
            chainProvider (unavailableChainBackend unservedReason)
        provider =
            base
                { providerServedNetwork = \(ServedNetworkRequest asked) -> do
                    record EvServed
                    pure $ case fsServed of
                        Serves number
                            | Network number == asked ->
                                Right
                                    (OperationAnswer (tagged AboutServedNetwork asked) AtTip asked ())
                            | otherwise ->
                                Left
                                    ( RefuseWrongNetwork
                                        (WrongNetworkRefusal asked (Network number))
                                    )
                        ServedUnavailable ->
                            Left (RefuseUnavailable (UnavailableRefusal "no genesis"))
                        ServedNotCovered ->
                            Left (RefuseNotCovered (NotCoveredRefusal OperationServedNetwork))
                , providerTip = \(TipRequest network) -> do
                    record EvTip
                    pure
                        ( Right
                            ( OperationAnswer
                                network
                                AtTip
                                (TipValue fsTip blockHash 10 0)
                                ()
                            )
                        )
                , providerOutputs = \request -> case outputsQuery request of
                    QueryInput reference -> do
                        record (EvOutputs reference)
                        pure
                            ( Right
                                ( OperationAnswer
                                    (outputsNetwork request)
                                    AtTip
                                    [ OutputEntry reference (Output bytes)
                                    | Just bytes <- [Map.lookup reference outputs]
                                    ]
                                    Nothing
                                )
                            )
                    QueryAddress (Address bytes) -> do
                        record (EvAddress bytes)
                        pure
                            ( Right
                                ( OperationAnswer
                                    (tagged AboutOutputs (outputsNetwork request))
                                    AtTip
                                    [ OutputEntry
                                        (txInputOf reference)
                                        (Output (serialize' (eraProtVerHigh @ConwayEra) out))
                                    | (address, held) <- fsAddressOutputs
                                    , address == bytes
                                    , (reference, out) <- held
                                    ]
                                    Nothing
                                )
                            )
                    _ ->
                        pure
                            ( Left
                                ( RefuseUnavailable
                                    (UnavailableRefusal "only input and address queries")
                                )
                            )
                , providerTransactions =
                    case fsTransactionsThrow of
                        Just why -> \_ -> ioError (userError why)
                        Nothing
                            | null fsTransactions -> providerTransactions base
                            | otherwise -> \request -> do
                                let ids =
                                        [ i
                                        | TxId i <- toList (transactionsTxIds request)
                                        ]
                                record (EvTransactions ids)
                                pure
                                    ( Right
                                        ( OperationAnswer
                                            (transactionsNetwork request)
                                            AtTip
                                            (fmap (served fsTransactions) (transactionsTxIds request))
                                            ()
                                        )
                                    )
                , providerProtocolParameters = \request -> do
                    record EvParameters
                    pure $ case fsParameters of
                        Just parameters ->
                            Right
                                ( OperationAnswer
                                    (tagged AboutParameters (protocolParametersNetwork request))
                                    AtTip
                                    parameters
                                    Nothing
                                )
                        Nothing ->
                            Left
                                ( RefuseUnavailable
                                    (UnavailableRefusal "the fake chain serves no parameters")
                                )
                , providerInclusion = \request -> do
                    let ids = [i | TxId i <- toList (inclusionTxIds request)]
                    sent <- wSent <$> readIORef ref
                    unless (null sent) $ do
                        now <- fsClock
                        modifyIORef' readClock (<> [now])
                        length <$> readIORef readClock >>= fsBeforeAnswer
                    when
                        (fsInclusionFault == Just InclusionBlocksAfterSend && not (null sent))
                        $ forever (threadDelay 1000000)
                    failing <- case fsInclusionFault of
                        Just (InclusionFailsAfterSend how limit)
                            | not (null sent) -> do
                                failed <- readIORef failedReads
                                if maybe True (failed <) limit
                                    then do
                                        modifyIORef' failedReads (+ 1)
                                        pure (Just (how, failed + 1))
                                    else pure Nothing
                        _ -> pure Nothing
                    case fsInclusionFault of
                        _
                            | Just (how, number) <- failing -> do
                                record (EvInclusion [(i, False) | i <- ids])
                                case how of
                                    ReadRefused ->
                                        pure
                                            ( Left
                                                ( RefuseUnavailable
                                                    (UnavailableRefusal (readFailureReason number))
                                                )
                                            )
                                    ReadThrows ->
                                        ioError (userError (T.unpack (readFailureReason number)))
                        Just InclusionUnavailable -> do
                            record (EvInclusion [(i, False) | i <- ids])
                            pure (Left (RefuseUnavailable (UnavailableRefusal "provider down")))
                        _ -> do
                            results <- mapM (lookupId ref fsTip) ids
                            record (EvInclusion (zip ids (map isIncluded results)))
                            let shown = case fsInclusionFault of
                                    Just InclusionShort -> take (length results - 1) results
                                    _ -> results
                            pure $ case shown of
                                [] -> Left (RefuseUnavailable (UnavailableRefusal "empty answer"))
                                r : rs ->
                                    Right
                                        (OperationAnswer (inclusionNetwork request) AtTip (r :| rs) ())
                }
        submitter =
            Submitter $ \(SignedTransaction bytes) -> do
                let identity = identityOf (txFromCbor bytes)
                world <- readIORef ref
                fsClock >>= \now -> modifyIORef' submitClock (<> [now])
                modifyIORef'
                    ref
                    ( \w ->
                        w
                            { wEvents = EvSubmit identity : wEvents w
                            , wSent = bytes : wSent w
                            }
                    )
                readIORef ref >>= fsAfterSubmission . length . wSent
                let tx = txFromCbor bytes
                    witnessed signer =
                        any
                            ( \w ->
                                detachedWitnessVKey w == signer
                                    && witnessVerifies tx w
                            )
                            (witnessesIn tx)
                    (plan, remaining) = case wPlans world of
                        _
                            | not (all witnessed fsSigners) ->
                                ( Reject "MissingVKeyWitnessesUTXOW: no valid witness of a required key"
                                , wPlans world
                                )
                        p : ps -> (p, ps)
                        [] ->
                            (Unknown "the fake chain has no plan for this submission" False, [])
                modifyIORef' ref (\w -> w{wPlans = remaining})
                case plan of
                    Accept lag -> do
                        modifyIORef'
                            ref
                            ( \w ->
                                w
                                    { wPending = Map.insert identity lag (wPending w)
                                    , wCounted = Map.insert identity (fromIntegral (max 1 lag)) (wCounted w)
                                    }
                            )
                        pure (Submitted (TxId identity))
                    AcceptNeverLands -> pure (Submitted (TxId identity))
                    Reject answer -> pure (Rejected answer)
                    Unknown reason lands -> do
                        when lands $
                            modifyIORef'
                                ref
                                (\w -> w{wHeld = Map.insert identity fsTip (wHeld w)})
                        pure (NotKnown reason)
    pure
        Fake
            { fakeBackend = ChainBackend provider submitter
            , fakeEvents = reverse . wEvents <$> readIORef ref
            , fakeSent = reverse . wSent <$> readIORef ref
            , fakeHeld = Map.keys . wHeld <$> readIORef ref
            , fakeSetPlans = \plans -> modifyIORef' ref (\w -> w{wPlans = plans})
            , fakeSubmitTimes = readIORef submitClock
            , fakeReadTimes = readIORef readClock
            }

-- | What the failed inclusion read of this number says: each one says another thing.
readFailureReason :: Int -> Text
readFailureReason number =
    "the fake chain failed its read number " <> T.pack (show number)

{- | How many inclusion reads the chain answered after the first submission,
those that failed too.
-}
inclusionReadsAfterSend :: Fake -> IO Int
inclusionReadsAfterSend fake = do
    events <- fakeEvents fake
    pure
        ( length
            [ ()
            | EvInclusion{} <- dropWhile (not . isSubmit) events
            ]
        )
  where
    isSubmit = \case
        EvSubmit{} -> True
        _ -> False

-- | What the chain says of one identity; a pending one is seen after its lag.
lookupId :: IORef World -> Word64 -> ByteString -> IO InclusionResult
lookupId ref slot identity = do
    world <- readIORef ref
    case ( Map.lookup identity (wHeld world)
         , Map.lookup identity (wPending world)
         ) of
        (Just at, _) ->
            pure (Included (ChainPoint at blockHash) (countOf world identity))
        (Nothing, Just lag)
            | lag <= 0 -> do
                modifyIORef'
                    ref
                    ( \w ->
                        w
                            { wHeld = Map.insert identity slot (wHeld w)
                            , wPending = Map.delete identity (wPending w)
                            }
                    )
                pure (Included (ChainPoint slot blockHash) (countOf world identity))
            | otherwise -> do
                modifyIORef'
                    ref
                    (\w -> w{wPending = Map.insert identity (lag - 1) (wPending w)})
                pure NotFound
        _ -> pure NotFound

-- | The confirmations of a transaction the chain holds: what its plan said, or one.
countOf :: World -> ByteString -> Word64
countOf world identity = Map.findWithDefault 1 identity (wCounted world)

txInputOf :: L.TxIn -> TxInput
txInputOf (L.TxIn (L.TxId h) (TxIx ix)) =
    TxInput (TxId (hashToBytes (extractHash h))) (fromIntegral ix)

-- * Scenarios

-- | A bundle of chained transactions, signed, on disk, and a chain that holds its funding.
data Scenario = Scenario
    { scDir :: FilePath
    , scTxs :: [ConwayTx]
    , scBundle :: FilePath
    , scBundleBytes :: ByteString
    , scWitnessDir :: FilePath
    , scFake :: Fake
    }

{- | Chained transactions of the fixed key: each spends the only output
of the one before, the first spends a funding output. The bounds are the
validity upper bounds, one per transaction.
-}
chainOf :: [Word64] -> [ConwayTx]
chainOf = go (funding 1)
  where
    go _ [] = []
    go input (bound : bounds) =
        let tx = txOf (spendingBody fixedKey [input] bound)
        in  tx : go (L.TxIn (txIdTx tx) (TxIx 0)) bounds

-- | The outputs the chain must hold for the inputs of a chain no earlier transaction produces.
fundedOutputs
    :: SignKeyDSIGN Ed25519DSIGN -> [ConwayTx] -> [(L.TxIn, TxOut ConwayEra)]
fundedOutputs key txs =
    [ (reference, paymentOutput (addressOf key))
    | reference <-
        toList (foldMap (\tx -> tx ^. bodyTxL . inputsTxBodyL) txs)
    , reference `notElem` produced
    ]
  where
    produced =
        [ L.TxIn (txIdTx tx) (TxIx ix)
        | tx <- txs
        , ix <- [0 .. 7]
        ]

-- | The bundle of transactions, as a file.
writeBundleFile :: FilePath -> [ConwayTx] -> IO ByteString
writeBundleFile path txs = do
    let bytes = encodeBundle (bundleOf txs)
    BS.writeFile path bytes
    pure bytes

-- | The witness of a key over a transaction, as the file @sign@ writes.
witnessFor
    :: SignKeyDSIGN Ed25519DSIGN -> ConwayTx -> (FilePath, DetachedWitness)
witnessFor key tx =
    (hexOf (identityOf tx) <> ".witness", witnessOver key tx)

-- | Write witnesses as files of a directory, each under its name.
writeWitnessFiles
    :: FilePath -> [(FilePath, DetachedWitness)] -> IO ()
writeWitnessFiles dir =
    mapM_
        ( \(name, witness) ->
            BS.writeFile
                (dir </> name)
                (encodeTextEnvelope (witnessEnvelope witness))
        )

-- | The provider the specs name; the fake chain never reads it.
koiosUrl :: String
koiosUrl = "http://fake.invalid/api/v1"

-- | The arguments of @submit@ for a scenario.
submitArgs :: Scenario -> [String]
submitArgs s =
    [ "submit"
    , scBundle s
    , "--witnesses"
    , scWitnessDir s
    , "--koios-url"
    , koiosUrl
    , "--network-magic"
    , "42"
    ]

-- | Three chained transactions, signed by the fixed key, on a chain that holds their funding.
withScenario :: (Scenario -> IO a) -> IO a
withScenario = withScenarioOf [10000, 10000, 10000] id

{- | A scenario of a chain with the given validity bounds, the chain's
setup adjusted as given.
-}
withScenarioOf
    :: [Word64] -> (FakeSetup -> FakeSetup) -> (Scenario -> IO a) -> IO a
withScenarioOf bounds adjust action = withTempDir "submit" $ \dir -> do
    let txs = chainOf bounds
        witnessDir = dir </> "witnesses"
        bundle = dir </> "bundle.json"
    bytes <- writeBundleFile bundle txs
    createDirectoryIfMissing True witnessDir
    writeWitnessFiles witnessDir [witnessFor fixedKey tx | tx <- txs]
    fake <-
        newFake
            (adjust setup{fsOutputs = fundedOutputs fixedKey txs})
    action
        Scenario
            { scDir = dir
            , scTxs = txs
            , scBundle = bundle
            , scBundleBytes = bytes
            , scWitnessDir = witnessDir
            , scFake = fake
            }

-- * Running the command

-- | Run @submit@ with the arguments of the scenario against its fake chain.
runSubmit :: Scenario -> IO (ExitCode, String, String)
runSubmit s = runSubmitArgs (scFake s) (submitArgs s)

{- | Read the arguments with the tree and run the command it names in this
process against a fake chain, with both standard streams captured. A
command line the tree does not read fails the spec.
-}
runSubmitArgs :: Fake -> [String] -> IO (ExitCode, String, String)
runSubmitArgs = runSubmitWith id

{- | The same, with the command itself run inside a wrapper: a limit on the
files it may write, say, that must not touch the capture around it.
-}
runSubmitWith
    :: (IO ExitCode -> IO ExitCode)
    -> Fake
    -> [String]
    -> IO (ExitCode, String, String)
runSubmitWith wrap fake args =
    parseWallet args >>= \case
        Left refusal -> do
            expectationFailure
                ("the tree does not read " <> unwords args <> ": " <> show refusal)
            error "unreachable"
        Right command ->
            capture
                (wrap (runWallet defaultWalletMount (fakeBackend fake) command))

{- | The same, the wait for the sent transaction taking its clock and its
sleep from the record given: a spec hands it a clock it moves itself.
-}
runSubmitWaiting
    :: Waiting -> Fake -> [String] -> IO (ExitCode, String, String)
runSubmitWaiting waiting fake args =
    parseWallet args >>= \case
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
                    (fakeBackend fake)
                    command
                )

{- | A clock a spec moves itself: it starts at zero, a sleep moves it by what
was asked and is kept, so what the command asked for is read back and
nothing is waited for.
-}
data FakeClock = FakeClock
    { fakeClockNow :: IO Int
    -- ^ the time, in microseconds
    , fakeWaiting :: Waiting
    -- ^ the clock and the sleep, as the command takes them
    , fakeSleeps :: IO [Int]
    -- ^ every sleep that was asked for, in microseconds, oldest first
    , fakeAdvance :: Int -> IO ()
    -- ^ let this many microseconds pass without a sleep: the time a read
    -- takes
    }

newFakeClock :: IO FakeClock
newFakeClock = do
    now <- newIORef 0
    asked <- newIORef []
    pure
        FakeClock
            { fakeClockNow = readIORef now
            , fakeWaiting =
                Waiting
                    { waitClock = readIORef now
                    , waitSleep = \n -> do
                        modifyIORef' asked (<> [n])
                        modifyIORef' now (+ n)
                    }
            , fakeSleeps = readIORef asked
            , fakeAdvance = \n -> modifyIORef' now (+ n)
            }

-- | The monotonic clock, in microseconds.
monotonicMicroseconds :: IO Int
monotonicMicroseconds =
    (`div` 1000) . fromIntegral <$> getMonotonicTimeNSec

{- | The same, with the command told that standard output is a terminal
(or is not): the seam the command calls with what it detected. Standard
output is still captured, so the specs read what it printed.
-}
runSubmitOnTerminal
    :: Bool -> Fake -> [String] -> IO (ExitCode, String, String)
runSubmitOnTerminal terminal = runSubmitOnTerminalWith terminal id

-- | The same, with the command run inside a wrapper.
runSubmitOnTerminalWith
    :: Bool
    -> (IO ExitCode -> IO ExitCode)
    -> Fake
    -> [String]
    -> IO (ExitCode, String, String)
runSubmitOnTerminalWith terminal wrap fake args =
    parseWallet args >>= \case
        Right (Submit options) ->
            capture
                ( wrap
                    ( runSubmitOn
                        terminal
                        (mountInvocation defaultWalletMount)
                        (fakeBackend fake)
                        options
                    )
                )
        other -> do
            expectationFailure
                ( "the tree does not read "
                    <> unwords args
                    <> " as submit: "
                    <> either show (const "another command") other
                )
            error "unreachable"

{- | Run the command as the program does, detecting standard output
itself, and with no capture: where standard output goes is the caller's.
-}
runSubmitUncaptured :: Fake -> [String] -> IO ExitCode
runSubmitUncaptured fake args =
    parseWallet args >>= \case
        Left refusal -> do
            expectationFailure
                ("the tree does not read " <> unwords args <> ": " <> show refusal)
            error "unreachable"
        Right command ->
            runWallet defaultWalletMount (fakeBackend fake) command

{- | Run an action with both standard streams going into pipes, and read
them back. Pipes and not files, so that a limit on the size of files, set
around the action, touches the files the action writes and not these.
-}
capture :: IO a -> IO (a, String, String)
capture act = do
    hFlush stdout
    hFlush stderr
    savedOut <- hDuplicate stdout
    savedErr <- hDuplicate stderr
    (outR, outW) <- createPipe
    (errR, errW) <- createPipe
    outVar <- newEmptyMVar
    errVar <- newEmptyMVar
    _ <- forkIO (hGetContents' outR >>= putMVar outVar)
    _ <- forkIO (hGetContents' errR >>= putMVar errVar)
    hDuplicateTo outW stdout
    hDuplicateTo errW stderr
    result <-
        act
            `finally` ( hFlush stdout
                            >> hFlush stderr
                            >> hDuplicateTo savedOut stdout
                            >> hDuplicateTo savedErr stderr
                      )
    hClose outW
    hClose errW
    hClose savedOut
    hClose savedErr
    out <- takeMVar outVar
    err <- takeMVar errVar
    pure (result, out, err)

{- | Run an action with its standard output going into a pipe, and read it
back; standard error is left where it is.
-}
captureOut :: IO a -> IO (a, String)
captureOut act = do
    hFlush stdout
    savedOut <- hDuplicate stdout
    (outR, outW) <- createPipe
    outVar <- newEmptyMVar
    _ <- forkIO (hGetContents' outR >>= putMVar outVar)
    hDuplicateTo outW stdout
    result <-
        act
            `finally` (hFlush stdout >> hDuplicateTo savedOut stdout)
    hClose outW
    hClose savedOut
    out <- takeMVar outVar
    pure (result, out)

{- | Run an action with the size of the files it may write limited to
nothing, so that writing any file fails as a full disk would, and the
signal that a limit sends ignored.
-}
withNoFileWrites :: IO a -> IO a
withNoFileWrites act = do
    before <- getResourceLimit ResourceFileSize
    previous <- installHandler sigXFSZ Ignore Nothing
    let hard = hardLimit before
    setResourceLimit
        ResourceFileSize
        ResourceLimits{softLimit = ResourceLimit 0, hardLimit = hard}
    act
        `finally` ( setResourceLimit ResourceFileSize before
                        >> void (installHandler sigXFSZ previous Nothing)
                  )

-- | The identities of what a fake chain was sent, in order.
sentIds :: Fake -> IO [ByteString]
sentIds fake = map (identityOf . txFromCbor) <$> fakeSent fake

-- * Oracles

-- | The blake2b-256 of bytes, by an independent library.
blake2b256 :: ByteString -> ByteString
blake2b256 bytes = BA.convert (hashWith Blake2b_256 bytes)

{- | The exact bytes of the body inside the CBOR of a transaction, cut by
position without decoding the body: an array of the body, the witness
set, the validity flag and the auxiliary data.
-}
bodySlice :: ByteString -> ByteString
bodySlice bytes =
    case deserialiseFromBytes decoder (BSL.fromStrict bytes) of
        Right (_, (start, end)) ->
            BS.take
                (fromIntegral (end - start))
                (BS.drop (fromIntegral start) bytes)
        Left failure -> error ("Support.Chain.bodySlice: " <> show failure)
  where
    decoder = do
        _ <- decodeListLenOrIndef
        (_, start, end) <- decodeWithByteSpan decodeTerm
        pure (start, end)

-- | The identities of transactions.
idsOf :: [ConwayTx] -> [ByteString]
idsOf = map identityOf

-- * Reading what a run printed

-- | The receipt a run printed on standard output.
receiptOf :: String -> IO Value
receiptOf out = case eitherDecodeStrict (BC.pack out) of
    Right value -> pure value
    Left failure ->
        fail ("standard output is not a receipt: " <> failure <> "\n" <> out)

{- | The outcome a receipt gives each transaction, in the receipt's order,
by identity in hex.
-}
outcomesOf :: Value -> [(Text, Text)]
outcomesOf value =
    [ (identity, outcome)
    | Object receipt <- [value]
    , Just (Array transactions) <- [KeyMap.lookup "transactions" receipt]
    , Object entry <- toList transactions
    , Just (String identity) <- [KeyMap.lookup "identity" entry]
    , Just (String outcome) <- [KeyMap.lookup "outcome" entry]
    ]

-- | One field of the top level of a receipt.
receiptField :: Key -> Value -> Maybe Value
receiptField key = \case
    Object receipt -> KeyMap.lookup key receipt
    _ -> Nothing

-- | One field of one transaction of a receipt, by identity in hex.
transactionField :: Text -> Key -> Value -> Maybe Value
transactionField identity key value =
    case [ entry
         | Object receipt <- [value]
         , Just (Array transactions) <- [KeyMap.lookup "transactions" receipt]
         , Object entry <- toList transactions
         , KeyMap.lookup "identity" entry == Just (String identity)
         ] of
        entry : _ -> KeyMap.lookup key entry
        [] -> Nothing

-- | The identity of a transaction in hex, as a receipt names it.
idText :: ConwayTx -> Text
idText = hexTextOf . identityOf

isIncluded :: InclusionResult -> Bool
isIncluded = \case
    Included{} -> True
    NotFound -> False

-- | The CBOR of a transaction as the bundle's envelope carries it.
txBytes :: ConwayTx -> ByteString
txBytes = serialize' (eraProtVerHigh @ConwayEra)

{- | The scenario's bundle file rewritten for another network; the identities
and so the witnesses are the same.
-}
setBundleMagic :: Scenario -> Word32 -> IO ()
setBundleMagic s magicOf =
    BS.writeFile
        (scBundle s)
        (encodeBundle (bundleOf (scTxs s)){bundleNetworkMagic = magicOf})

-- | Why a read the fake chain does not serve is refused.
unservedReason :: Text
unservedReason = "the fake chain does not serve this read"

-- | What the chain says of one transaction it is asked for.
served :: [ConwayTx] -> TxId -> TransactionResult
served known (TxId identity) =
    case [tx | tx <- known, identityOf tx == identity] of
        tx : _ ->
            TransactionFound
                TxMaterial
                    { txBody = TransactionBody (bodyBytesOf tx)
                    , txWitnesses =
                        WitnessSet (serialize' (eraProtVerHigh @ConwayEra) (tx ^. witsTxL))
                    , txAuxiliary = Nothing
                    , txValid = True
                    }
        [] -> TransactionNotFound

{- | Make standard error a pipe nobody reads: every later write to it fails
with a broken pipe, as one does when the stream behind it is gone. A
command that captures standard error puts it back when it ends.
-}
closeStandardError :: IO ()
closeStandardError = do
    -- the capture gave standard error the buffering of a pipe; the program's own is none
    hSetBuffering stderr NoBuffering
    (readEnd, writeEnd) <- Posix.createPipe
    Posix.closeFd readEnd
    _ <- Posix.dupTo writeEnd Posix.stdError
    Posix.closeFd writeEnd

-- | Run an action and put standard error back as it was when it ends.
restoringStandardError :: IO a -> IO a
restoringStandardError act = do
    saved <- Posix.dup Posix.stdError
    act
        `finally` (Posix.dupTo saved Posix.stdError >> Posix.closeFd saved)
