{-# LANGUAGE TypeApplications #-}

{- |
Module      : Cardano.Wallet.Tools.Wallet.Command.Submit
Description : @submit@: send a signed bundle without sending anything twice
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The command the person who holds the witnesses runs. Its order is part
of its promise:

1. read the bundle and check it, read the witnesses (the paths of
   @--witnesses@, a directory standing for its @.witness@ files, or else the
   file @sign@ writes for each transaction beside the bundle), and pair each
   witness with the body its signature verifies against. Two files that
   witness one transaction with one key are refused here, before any
   file is named. A file of a directory that verifies against no
   transaction is set aside. None of this reads the chain.
2. weigh the network: the one the bundle is for, the one the settings
   select and the one the provider reports must be one.
3. read the chain once: where each transaction sits, the tip, and the
   inputs of the transactions still to send that no earlier transaction
   of the bundle produces. Then say on standard error which files were
   used and which set aside (a file of a directory whose key no
   transaction needs is set aside too, and so is any file for a
   transaction the chain holds), before anything is sent.
4. plan: every refusal (a witness nobody needs, a missing one, an input
   found nowhere, an expired body) comes before the first send.
5. send, in the bundle's order, each transaction the chain does not hold,
   with exactly its witnesses attached to the body the bundle carries,
   and wait until the chain shows it before the next. An answer that does
   not say whether a transaction was accepted stops the run, and nothing
   is sent again within it.

The command keeps no state: a run after a crash finds what landed and
sends only the rest. Whatever the outcome, the receipt is printed on
standard output when the bundle could be read: a summary of it when
standard output is a terminal and @--json@ is not given, the JSON receipt
otherwise. The file of @--receipt@ always holds the JSON.
-}
module Cardano.Wallet.Tools.Wallet.Command.Submit
    ( SubmitOptions (..)
    , SubmitTerms (..)
    , submitParser
    , Waiting (..)
    , HowToCheck (..)
    , realWaiting
    , pollMicroseconds
    , runSubmit
    , runSubmitWaiting
    , runSubmitOn
    , runSubmitOnWaiting
    , submitBundle
    , submitBundleWaiting
    , submitStatuses
    ) where

import Cardano.Ledger.Api.Tx.Out (TxOut)
import Cardano.Ledger.BaseTypes (SlotNo (..))
import Cardano.Ledger.Binary (serialize')
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (TopTx, Tx, eraProtVerHigh)
import Cardano.Ledger.TxIn (TxIn)
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , BundleTransaction (..)
    , bundleBytesHash
    , bundleRefusals
    , decodeBundle
    , renderBundleRefusal
    )
import Cardano.Wallet.Tools.Ledger.Envelope
    ( decodeTransactionEnvelope
    , hexText
    )
import Cardano.Wallet.Tools.Ledger.Submit
    ( ChainPoint (..)
    , InclusionStatus (..)
    , PlanStep (..)
    , SubmitRefusal
    , bundleResolution
    , decodeOutput
    , duplicateWitness
    , matchWitnesses
    , planSubmission
    , renderSubmitRefusal
    , txInParts
    )
import Cardano.Wallet.Tools.Ledger.Witness (assembleWitnessed)
import Cardano.Wallet.Tools.Sign (DetachedWitness)
import Cardano.Wallet.Tools.Wallet.Backend
    ( ChainBackend (..)
    , ProviderSettings (..)
    , trySync
    )
import Cardano.Wallet.Tools.Wallet.Receipt
    ( Entry (..)
    , How (..)
    , Outcome (..)
    , Point (..)
    , Receipt (..)
    , renderReceipt
    )
import Cardano.Wallet.Tools.Wallet.ReceiptSummary (renderSummary)
import Cardano.Wallet.Tools.Wallet.Settings
    ( bundleFile
    , confirmTimeoutSetting
    , jsonReceipt
    , providerSettingsParser
    , receiptFile
    , witnessPaths
    )
import Cardano.Wallet.Tools.Wallet.SubmitWitnesses
    ( Origin (..)
    , Why
    , WitnessFile (..)
    , explainRefusal
    , filesUsed
    , placeOf
    , readWitnessFiles
    , renderSetAside
    , setAsideByNeed
    , setAsideOffline
    )
import Control.Concurrent (threadDelay)
import Control.Exception
    ( IOException
    , try
    )
import Control.Monad (forM, join, unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except
    ( ExceptT (..)
    , except
    , runExceptT
    , throwE
    )
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (toList)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (intercalate, sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word32, Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Lockness.Seam.Objects qualified as L
import Lockness.Seam.Provider (Provider (..))
import Lockness.Submit
    ( SignedTransaction (..)
    , SubmitResult (..)
    , Submitter (..)
    )
import OptEnvConf (Parser)
import System.Directory (doesPathExist)
import System.Exit (ExitCode (..))
import System.IO
    ( Handle
    , hClose
    , hFlush
    , hIsTerminalDevice
    , hPutStrLn
    , stderr
    , stdout
    )
import System.IO.Error (isAlreadyExistsError)
import System.Posix.IO
    ( OpenMode (WriteOnly)
    , creat
    , defaultFileFlags
    , exclusive
    , fdToHandle
    , nofollow
    , openFd
    )
import System.Timeout (timeout)

-- | What @submit@ was asked to do.
data SubmitOptions = SubmitOptions
    { submitBundlePath :: FilePath
    , submitWitnessPaths :: [FilePath]
    , submitProvider :: ProviderSettings
    , submitReceiptPath :: Maybe FilePath
    , submitJson :: Bool
    , submitConfirmSeconds :: Int
    }
    deriving stock (Eq, Show)

-- | The settings @submit@ reads, from the shared group.
submitParser :: Parser SubmitOptions
submitParser =
    SubmitOptions
        <$> bundleFile
        <*> witnessPaths
        <*> providerSettingsParser
        <*> receiptFile
        <*> jsonReceipt
        <*> confirmTimeoutSetting "run submit on the bundle again"

{- | The statuses of @submit@ and what each says. Singular's numbers where
the outcome is the same.
-}
submitStatuses :: [(Int, String)]
submitStatuses =
    [
        ( 10
        , "submit refused before anything was sent: the bundle, a witness, the network or the plan is at fault"
        )
    ,
        ( 11
        , "submit stopped: the ledger refused a transaction, which the receipt names"
        )
    ,
        ( 12
        , "submit could not read the provider, or its network is not known: nothing was sent after the failure"
        )
    ,
        ( 13
        , "send or submit stopped: a transaction was accepted and not seen on the chain in time; a failed read of the chain is tried again until --confirm-timeout runs out; it is not sent again in the run"
        )
    ,
        ( 15
        , "send or submit stopped partway: the answer to the submission itself failed or was not understood, so the outcome of the transaction is not known; for submit, run it on the bundle again; for send to the chain, check the transaction named in the receipt on the chain before sending the payment again"
        )
    ,
        ( 26
        , "submit sent everything and the copy of the receipt in the file of --receipt was not completed: standard output holds the whole receipt"
        )
    ]

{- | Where the wait for a sent transaction gets its time: a clock, in
microseconds, that only goes forward, and a sleep, in microseconds. The
command fills it with the monotonic clock and 'threadDelay'; a test hands
it a clock it moves itself, so the wait is judged without waiting.
-}
data Waiting = Waiting
    { waitClock :: IO Int
    , waitSleep :: Int -> IO ()
    }

{- | What the stop for a transaction that was accepted and not seen tells its
reader to do: @ is run on the bundle again, which finds the
transaction if it has landed and otherwise submits it again; a @ to the
chain writes no bundle, so its reader checks the transaction on the chain.
-}
data HowToCheck = RunSubmitAgain | CheckOnTheChain

-- | The monotonic clock and 'threadDelay'.
realWaiting :: Waiting
realWaiting =
    Waiting
        { waitClock = (`div` 1000) . fromIntegral <$> getMonotonicTimeNSec
        , waitSleep = threadDelay
        }

-- | How long the wait pauses between two reads of the chain.
pollMicroseconds :: Int
pollMicroseconds = 500000

-- | How a run ended: its status, its name in the receipt, and why.
data Ending = Ending
    { endStatus :: Int
    , endName :: Text
    , endReason :: Maybe String
    }

-- | A run that ended, and what it can say of each transaction.
type Told = (Ending, [Entry])

{- | What a run is held to besides the bundle and its witnesses: the network
the settings select, and how long an accepted transaction may wait to be
seen on the chain.
-}
data SubmitTerms = SubmitTerms
    { termsMagic :: Word32
    , termsConfirmSeconds :: Int
    }
    deriving stock (Eq, Show)

{- | Perform the command: read the files, send what is to be sent, print the
receipt on standard output and, when asked, into its file, say why it
stopped on standard error, and end with the status of the run.
-}
runSubmit :: String -> ChainBackend -> SubmitOptions -> IO ExitCode
runSubmit = runSubmitWaiting realWaiting

{- | The same, the wait for a sent transaction taking its clock and its sleep
from the record given: a test hands it a clock it moves itself.
-}
runSubmitWaiting
    :: Waiting -> String -> ChainBackend -> SubmitOptions -> IO ExitCode
runSubmitWaiting waiting label backend options = do
    terminal <- hIsTerminalDevice stdout
    runSubmitOnWaiting waiting terminal label backend options

{- | The same, told whether standard output is a terminal: the seam the
command calls with what it detected.
-}
runSubmitOn
    :: Bool -> String -> ChainBackend -> SubmitOptions -> IO ExitCode
runSubmitOn = runSubmitOnWaiting realWaiting

-- | The same, with the clock and the sleep of the wait given.
runSubmitOnWaiting
    :: Waiting
    -> Bool
    -> String
    -> ChainBackend
    -> SubmitOptions
    -> IO ExitCode
runSubmitOnWaiting waiting terminal label backend options =
    receiptPathFree (submitReceiptPath options) >>= \case
        Left message -> refusedPlainly message
        Right () ->
            readBundleBytes (submitBundlePath options) >>= \case
                Left message -> refusedPlainly message
                Right bytes -> case checkedBundle bytes of
                    Left message -> refusedPlainly message
                    Right bundle ->
                        openReceipt (submitReceiptPath options) >>= \case
                            Left message -> refusedPlainly message
                            Right file -> do
                                (receipt, code) <-
                                    readWitnessFiles place bundle >>= \case
                                        Left message ->
                                            pure
                                                ( refusalReceipt bundle bytes message
                                                , ExitFailure 10
                                                )
                                        Right files -> do
                                            submitBundleWith
                                                waiting
                                                RunSubmitAgain
                                                (explainRefusal place)
                                                ( \used aside -> do
                                                    mapM_
                                                        (say . ("witness file: " <>))
                                                        (filesUsed bundle used)
                                                    mapM_
                                                        (say . renderSetAside)
                                                        (sortOn fst aside)
                                                )
                                                backend
                                                terms
                                                bytes
                                                files
                                                >>= \case
                                                    Right done -> pure done
                                                    Left message ->
                                                        pure
                                                            ( refusalReceipt bundle bytes message
                                                            , ExitFailure 10
                                                            )
                                let json = renderReceipt receipt
                                notCopied <- maybe (pure Nothing) (writeReceipt json) file
                                let copied = isNothing notCopied
                                -- the summary is for a person who needs nothing else
                                -- from standard output: a copy that was asked for and
                                -- not completed leaves the whole JSON receipt there,
                                -- before anything is said of it on standard error
                                BS.putStr
                                    ( if terminal && not (submitJson options) && copied
                                        then renderSummary receipt
                                        else json
                                    )
                                hFlush stdout
                                mapM_ sayAfterwards notCopied
                                mapM_ (sayAfterwards . T.unpack) (receiptReason receipt)
                                pure
                                    ( if copied || code /= ExitSuccess
                                        then code
                                        else ExitFailure 26
                                    )
  where
    place = placeOf (submitBundlePath options) (submitWitnessPaths options)
    terms =
        SubmitTerms
            { termsMagic = koiosMagic (submitProvider options)
            , termsConfirmSeconds = submitConfirmSeconds options
            }
    say message = hPutStrLn stderr (label <> ": " <> message)
    refusedPlainly message = say message >> pure (ExitFailure 10)
    -- standard output holds the receipt by now: a diagnostic that cannot be
    -- written changes neither it nor the status
    sayAfterwards message =
        try (say message) >>= \case
            Right () -> pure ()
            Left (_ :: IOException) -> pure ()
    -- what could not be said of a copy that was not completed
    writeReceipt bytes (path, handle) =
        try (BS.hPut handle bytes >> hClose handle) >>= \case
            Right () -> pure Nothing
            Left (_ :: IOException) ->
                pure (Just ("the receipt copy could not be completed: " <> path))

-- | A receipt of a run that refused before it read the chain.
refusalReceipt :: Bundle -> ByteString -> String -> Receipt
refusalReceipt bundle bytes reason =
    receiptOf bytes (stoppedBefore bundle 10 "refused" reason)

receiptOf :: ByteString -> Told -> Receipt
receiptOf bytes (ending, entries) =
    Receipt
        { receiptBundleHash = bundleBytesHash bytes
        , receiptOutcome = endName ending
        , receiptReason = T.pack <$> endReason ending
        , receiptEntries = entries
        }

exitOf :: Int -> ExitCode
exitOf 0 = ExitSuccess
exitOf n = ExitFailure n

-- | The receipt file must not exist: the run refuses before it sends.
receiptPathFree :: Maybe FilePath -> IO (Either String ())
receiptPathFree = \case
    Nothing -> pure (Right ())
    Just path -> do
        exists <- doesPathExist path
        pure
            ( if exists
                then Left ("the receipt file exists: " <> path)
                else Right ()
            )

{- | The receipt file, created before anything is sent, so that a path that
cannot be written is refused and not found out afterwards.
-}
openReceipt
    :: Maybe FilePath -> IO (Either String (Maybe (FilePath, Handle)))
openReceipt = \case
    Nothing -> pure (Right Nothing)
    Just path ->
        try
            ( openFd
                path
                WriteOnly
                defaultFileFlags
                    { exclusive = True
                    , creat = Just 0o644
                    , nofollow = True
                    }
            )
            >>= \case
                Left e
                    | isAlreadyExistsError e ->
                        pure (Left ("the receipt file exists: " <> path))
                    | otherwise ->
                        pure (Left ("the receipt file cannot be created: " <> path))
                Right fd -> Right . Just . (,) path <$> fdToHandle fd

-- | The bytes of the bundle file.
readBundleBytes :: FilePath -> IO (Either String ByteString)
readBundleBytes path =
    either
        ( \(_ :: IOException) -> Left ("cannot read the bundle file: " <> path)
        )
        Right
        <$> try (BS.readFile path)

-- | The bundle the bytes hold, decoded and held to the checks of its own.
checkedBundle :: ByteString -> Either String Bundle
checkedBundle bytes = do
    bundle <- first renderBundleRefusal (decodeBundle bytes)
    case bundleRefusals bundle of
        [] -> Right bundle
        refusals -> Left (intercalate "; " (map renderBundleRefusal refusals))

-- | Every transaction of the bundle, in its order, told as not sent.
untold :: Bundle -> [Entry]
untold bundle =
    [ Entry (bundleTxIdentity t) NotSent (bundleTxEffects t)
    | t <- toList (bundleTransactions bundle)
    ]

-- | A run that ended before anything was sent.
stoppedBefore :: Bundle -> Int -> Text -> String -> Told
stoppedBefore bundle status name reason =
    (Ending status name (Just reason), untold bundle)

{- | Submit the bundle a file holds, with its witnesses, to the chain behind
the backend: the checks, the network, the plan, and then the sends in order,
each seen on the chain before the next. The receipt says what became of every
transaction and the status how the run ended; its hash is the hash of the
bytes given, which are the bundle that was sent. Bytes that are not a bundle
that passes its own checks are refused, with the reason, and nothing is read.
-}
submitBundle
    :: ChainBackend
    -> SubmitTerms
    -> ByteString
    -> [DetachedWitness]
    -> IO (Either String (Receipt, ExitCode))
submitBundle = submitBundleWaiting realWaiting RunSubmitAgain

-- | The same, with the clock and the sleep of the wait given.
submitBundleWaiting
    :: Waiting
    -> HowToCheck
    -> ChainBackend
    -> SubmitTerms
    -> ByteString
    -> [DetachedWitness]
    -> IO (Either String (Receipt, ExitCode))
submitBundleWaiting waiting how backend terms bytes =
    submitBundleWith
        waiting
        how
        renderSubmitRefusal
        (\_ _ -> pure ())
        backend
        terms
        bytes
        . map (WitnessFile "" Named)

{- | The same, with the refusal of the plan worded by the caller: the command
says where it looked for the witnesses. The witnesses come with the files
they were read from; a file a directory listed is set aside when its
witness cannot be used with the bundle, and the caller is told which files
were used and which set aside, once the chain has been read and before
anything is sent.
-}
submitBundleWith
    :: Waiting
    -> HowToCheck
    -> (SubmitRefusal -> String)
    -> ([WitnessFile] -> [(FilePath, Why)] -> IO ())
    -> ChainBackend
    -> SubmitTerms
    -> ByteString
    -> [WitnessFile]
    -> IO (Either String (Receipt, ExitCode))
submitBundleWith waiting how explain announce backend terms bytes found =
    case checkedBundle bytes of
        Left why -> pure (Left why)
        Right bundle ->
            Right
                <$> submitChecked
                    waiting
                    how
                    explain
                    announce
                    backend
                    terms
                    bundle
                    bytes
                    found

submitChecked
    :: Waiting
    -> HowToCheck
    -> (SubmitRefusal -> String)
    -> ([WitnessFile] -> [(FilePath, Why)] -> IO ())
    -> ChainBackend
    -> SubmitTerms
    -> Bundle
    -> ByteString
    -> [WitnessFile]
    -> IO (Receipt, ExitCode)
submitChecked waiting how explain announce backend terms bundle bytes found = do
    said <- newIORef False
    let announceOnce used aside = do
            already <- readIORef said
            writeIORef said True
            unless already (announce used aside)
    result <-
        case duplicateWitness bundle (map foundWitness found) of
            -- two files of one transaction with one key: refused before
            -- anything is announced
            Just refusal -> do
                writeIORef said True
                pure (Left (refused (explain refusal)))
            Nothing -> runExceptT (run announceOnce)
    -- a run that stopped before the chain was read still names what the
    -- directory set aside, before the refusal is told
    announceOnce [] asideOffline
    let told = either id id result
    pure (receiptOf bytes told, exitOf (endStatus (fst told)))
  where
    (fits, asideOffline) = setAsideOffline bundle found
    run announceOnce = do
        _ <-
            except
                ( first
                    (refused . explain)
                    (matchWitnesses bundle (map foundWitness fits))
                )
        agreeOnNetwork provider bundle magic
        bodies <-
            except . forM transactions $ \t ->
                first
                    ( const
                        ( refused
                            ( "the transaction "
                                <> hexText (bundleTxIdentity t)
                                <> " does not decode"
                            )
                        )
                    )
                    (decodeTransactionEnvelope (bundleTxEnvelope t))
        (statuses, tip, resolved) <- chainFacts provider bundle magic bodies
        let (used, asideByNeed) =
                setAsideByNeed bundle resolved statuses fits
        () <- liftIO (announceOnce used (asideOffline <> asideByNeed))
        plan <-
            except
                ( first
                    (refused . explain)
                    ( planSubmission
                        bundle
                        (map foundWitness used)
                        resolved
                        statuses
                        tip
                    )
                )
        liftIO
            ( sendInOrder
                waiting
                how
                backend
                network
                (termsConfirmSeconds terms)
                (NE.toList plan)
            )
    provider = chainProvider backend
    magic = termsMagic terms
    network = L.Network (fromIntegral magic)
    transactions = toList (bundleTransactions bundle)
    refused = stoppedBefore bundle 10 "refused"

-- * The network

{- | The network of the bundle, of the settings and of the provider's
genesis must be one. A provider that cannot say is a refusal, never a
guess.
-}
agreeOnNetwork
    :: Provider -> Bundle -> Word32 -> ExceptT Told IO ()
agreeOnNetwork provider bundle settings =
    liftIO
        ( trySync
            ( providerServedNetwork
                provider
                (L.ServedNetworkRequest (L.Network (fromIntegral settings)))
            )
        )
        >>= \case
            Left e -> unknown 12 (show e)
            Right (Right answer) -> judge (L.answerValue answer)
            Right (Left (L.RefuseWrongNetwork wrong)) ->
                judge (L.wrongServed wrong)
            Right (Left (L.RefuseUnavailable (L.UnavailableRefusal why))) ->
                unknown 12 (T.unpack why)
            Right (Left other) -> unknown 10 (show other)
  where
    bundleMagic = bundleNetworkMagic bundle
    judge (L.Network served)
        | fromIntegral bundleMagic == served
            && fromIntegral settings == served =
            pure ()
        | otherwise =
            throwE
                ( stoppedBefore
                    bundle
                    10
                    "refused"
                    ("the networks differ: " <> names (show served))
                )
    unknown status why =
        throwE
            ( stoppedBefore
                bundle
                status
                (if status == 12 then "provider-unavailable" else "refused")
                ( "the network of the provider is not known ("
                    <> why
                    <> "): "
                    <> names "unknown"
                )
            )
    names provider' =
        "the bundle is for network "
            <> show bundleMagic
            <> ", the settings select network "
            <> show settings
            <> ", the provider's network is "
            <> provider'

-- * The chain, read once

-- | The provider could not be read: nothing was sent.
unreadable :: Bundle -> String -> Told
unreadable bundle why =
    stoppedBefore
        bundle
        12
        "provider-unavailable"
        ("the provider could not be read: " <> why)

-- | One read of the provider: its answer, or why it could not be had.
readOf
    :: Bundle
    -> IO (Either L.Refusal a)
    -> ExceptT Told IO a
readOf bundle action =
    liftIO (trySync action) >>= \case
        Left e -> throwE (unreadable bundle (show e))
        Right (Left refusal) -> throwE (unreadable bundle (show refusal))
        Right (Right answer) -> pure answer

-- | The chain's view of a point of its own as the planner takes it.
statusOf :: L.InclusionResult -> InclusionStatus
statusOf = \case
    L.Included (L.ChainPoint slot (L.BlockHash hash)) confirmations ->
        IncludedAt (At (SlotNo slot) hash) confirmations
    L.NotFound -> NotOnChain

{- | Where each transaction sits, the tip, and the inputs of the
transactions still to send: an input an earlier transaction of the bundle
produces comes from it, every other from the chain. An input the chain
does not hold is left out, for the plan to refuse by name.
-}
chainFacts
    :: Provider
    -> Bundle
    -> Word32
    -> [Tx TopTx ConwayEra]
    -> ExceptT
        Told
        IO
        (Map ByteString InclusionStatus, Word64, Map TxIn (TxOut ConwayEra))
chainFacts provider bundle magic bodies = do
    let identities = map bundleTxIdentity transactions
        network = L.Network (fromIntegral magic)
    included <-
        readOf bundle . providerInclusion provider $
            L.InclusionRequest
                network
                L.AtTip
                (NE.fromList (map L.TxId identities))
    let results = toList (L.answerValue included)
    when (length results /= length identities) $
        throwE
            ( unreadable
                bundle
                "it answered for another number of transactions than were asked about"
            )
    let statuses = Map.fromList (zip identities (map statusOf results))
    tip <- readOf bundle (providerTip provider (L.TipRequest network))
    let (fromBundle, fromChain) =
            bundleResolution
                [ (body, not (onChain (Map.lookup identity statuses)))
                | (identity, body) <- zip identities bodies
                ]
    held <- forM (Set.toList fromChain) $ \input -> do
        let (txid, index) = txInParts input
            reference = L.TxInput (L.TxId txid) index
        answer <-
            readOf bundle . providerOutputs provider $
                L.OutputsRequest network L.AtTip (L.QueryInput reference)
        case [ bytes
             | L.OutputEntry found (L.Output bytes) <- L.answerValue answer
             , found == reference
             ] of
            [] -> pure []
            bytes : _ -> case decodeOutput bytes of
                Right out -> pure [(input, out)]
                Left why ->
                    throwE
                        ( unreadable
                            bundle
                            ("it returned bytes that are not an output: " <> why)
                        )
    pure
        ( statuses
        , L.tipSlot (L.answerValue tip)
        , Map.union fromBundle (Map.fromList (concat held))
        )
  where
    transactions = toList (bundleTransactions bundle)
    onChain = \case
        Just IncludedAt{} -> True
        _ -> False

-- * The sends

{- | Send each transaction the plan says to send, in order, and wait until
the chain shows it before the next; a transaction the chain holds is
skipped. The first answer that is not an acceptance stops the run, and
the transactions after it are told as not sent.
-}
sendInOrder
    :: Waiting
    -> HowToCheck
    -> ChainBackend
    -> L.Network
    -> Int
    -> [PlanStep]
    -> IO Told
sendInOrder waiting how backend network seconds = go []
  where
    go done [] = pure (Ending 0 "success" Nothing, reverse done)
    go done (PlanFound t point confirmations : rest) =
        go
            ( entry t (Confirmed Found (Just (pointOf point confirmations))) : done
            )
            rest
    go done (PlanSend t tx witnesses : rest) = do
        let identity = bundleTxIdentity t
            name = hexText identity
            bytes =
                serialize'
                    (eraProtVerHigh @ConwayEra)
                    (assembleWitnessed tx witnesses)
            stop outcome status ending why =
                pure
                    ( Ending status ending (Just why)
                    , reverse done
                        <> [entry t outcome]
                        <> map told rest
                    )
            unknown why =
                stop
                    SentUnknown
                    15
                    "partial"
                    ( "the outcome of "
                        <> name
                        <> " is not known; it may or may not have been accepted, and nothing is sent again: "
                        <> why
                    )
        trySync (submitTx (chainSubmitter backend) (SignedTransaction bytes)) >>= \case
            Left e -> unknown (show e)
            Right (NotKnown why) -> unknown (T.unpack why)
            Right (Rejected answer) ->
                stop
                    (Refused (TE.decodeUtf8With lenientDecode answer))
                    11
                    "ledger-refused"
                    (name <> " was refused by the ledger")
            Right (Submitted (L.TxId named))
                | named /= identity ->
                    unknown "the provider named another transaction than the one sent"
                | otherwise -> do
                    started <- waitClock waiting
                    lastFailure <- newIORef Nothing
                    -- one timer around the whole wait, as there always was, for a
                    -- read that blocks; the clock of the wait says when the
                    -- deadline passed
                    outcome <-
                        timeout
                            (seconds * 1000000)
                            (confirmed lastFailure (started + seconds * 1000000) identity)
                    case join outcome of
                        Nothing -> do
                            failure <- readIORef lastFailure
                            stop
                                SentUnknown
                                13
                                "timeout"
                                ( name
                                    <> " was accepted and not seen on the chain within "
                                    <> show seconds
                                    <> " seconds"
                                    <> maybe
                                        ""
                                        (", the last failed read of the chain: " <>)
                                        failure
                                    <> "; it is not sent again in this run; "
                                    <> case how of
                                        RunSubmitAgain ->
                                            "to check it, run submit on the bundle again: it finds the transaction if it has landed, and otherwise submits the same transaction again, which cannot pay twice"
                                        CheckOnTheChain ->
                                            "check it on the chain before sending the payment again: sending it again may pay twice"
                                )
                        Just point ->
                            go (entry t (Confirmed Sent (Just point)) : done) rest
    entry t outcome =
        Entry (bundleTxIdentity t) outcome (bundleTxEffects t)
    told = \case
        PlanSend t _ _ -> entry t NotSent
        PlanFound t point confirmations ->
            entry t (Confirmed Found (Just (pointOf point confirmations)))
    pointOf point confirmations = case point of
        At (SlotNo slot) hash -> Point slot hash confirmations
        Genesis -> Point 0 BS.empty confirmations
    -- ask until the chain shows the transaction or the deadline, on the clock
    -- of the wait, passes: no read begins at or after it, and a read that is
    -- still blocked at it is given up. Nothing is the deadline. A read that
    -- fails is asked again as one that shows nothing yet is, after the same
    -- pause, and what it failed with is kept for the message of a wait that
    -- runs out.
    confirmed lastFailure deadline identity = do
        now <- waitClock waiting
        if now >= deadline
            then pure Nothing
            else do
                answer <- readOnce identity
                answered <- waitClock waiting
                -- an answer that comes after the deadline is not accepted,
                -- whatever it says
                if answered >= deadline
                    then pure Nothing
                    else case answer of
                        Right (Just point) -> pure (Just point)
                        _ -> do
                            either
                                (writeIORef lastFailure . Just)
                                (const (pure ()))
                                answer
                            waitSleep
                                waiting
                                (max 0 (min pollMicroseconds (deadline - answered)))
                            confirmed lastFailure deadline identity
    -- one read: what it failed with, the point where the transaction is, or
    -- nothing yet
    readOnce identity =
        trySync
            ( providerInclusion
                (chainProvider backend)
                (L.InclusionRequest network L.AtTip (L.TxId identity :| []))
            )
            >>= \case
                Left e -> pure (Left (show e))
                Right (Left refusal) -> pure (Left (show refusal))
                Right (Right answer) -> case NE.head (L.answerValue answer) of
                    L.Included (L.ChainPoint slot (L.BlockHash hash)) confirmations ->
                        pure (Right (Just (Point slot hash confirmations)))
                    L.NotFound -> pure (Right Nothing)
