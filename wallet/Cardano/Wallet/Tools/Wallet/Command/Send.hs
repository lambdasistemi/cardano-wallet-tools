{- |
Module      : Cardano.Wallet.Tools.Wallet.Command.Send
Description : @send@: pay ada and tokens from the wallet
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The command a person runs to pay. Its order is part of its promise:

1. read what was asked: every recipient, and with @--bundle@ the wallet
   address; nothing of the chain is read yet.
2. weigh the network: the one the settings select, the one the provider
   serves and the one of every address named must be one, and a provider
   that cannot say means nothing is built.
3. with a vault or a key file, open it (the passphrase is read once) to
   learn the wallet's address.
4. read the wallet's outputs and the protocol parameters, build the
   payment, and show on standard error what leaves the wallet.
5. ask on the terminal whether to go on, unless told to.
6. sign and send through the existing paths of @sign@ and @submit@ and
   print the transaction id, or, for a wallet held elsewhere, write the
   bundle for @sign@ and @submit@.

Every refusal of the command itself ends with status 27 and names what
is wrong. Once sending, the statuses and the receipt are @submit@'s.
-}
module Cardano.Wallet.Tools.Wallet.Command.Send
    ( SendOptions (..)
    , SendTarget (..)
    , sendParser
    , runSend
    , runSendWith
    , runSendWaiting
    , sendRefused
    ) where

import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Address (Addr (..))
import Cardano.Ledger.Api.Tx (mkBasicTx)
import Cardano.Ledger.Api.Tx.Body (inputsTxBodyL)
import Cardano.Ledger.Api.Tx.Out (TxOut)
import Cardano.Ledger.BaseTypes (Network (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Hashes (extractHash)
import Cardano.Ledger.TxIn (TxId (..), TxIn (..))
import Cardano.Wallet.Tools.Ledger.Address
    ( addressText
    , enterpriseAddr
    , networkOfMagic
    )
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , BundleTransaction (..)
    , bodyDeadline
    , bodyIdentity
    , bundleRefusals
    , encodeBundle
    , isNetworkRefusal
    , renderBundleRefusal
    )
import Cardano.Wallet.Tools.Ledger.Envelope
    ( hexText
    , transactionEnvelope
    )
import Cardano.Wallet.Tools.Ledger.Payment
    ( Payment (..)
    , PaymentRefusal (..)
    , Recipient (..)
    , buildPayment
    , holdings
    , paymentSummary
    , renderAda
    , renderAsset
    , renderHoldings
    )
import Cardano.Wallet.Tools.Ledger.Recipient
    ( parseAddress
    , parseRecipient
    )
import Cardano.Wallet.Tools.Ledger.SignBundle
    ( bundleWitnesses
    , renderSignRefusal
    )
import Cardano.Wallet.Tools.Selection.Strategy (Shortfall (..))
import Cardano.Wallet.Tools.Sign (Signer)
import Cardano.Wallet.Tools.Vault.Payload
    ( OpenedKey
    , signerFromKey
    , verificationKey
    )
import Cardano.Wallet.Tools.Wallet.Backend
    ( ChainBackend (..)
    , ProviderSettings (..)
    )
import Cardano.Wallet.Tools.Wallet.Chain
    ( producersOf
    , protocolParameters
    , servedNetwork
    , walletOutputs
    )
import Cardano.Wallet.Tools.Wallet.Command.Submit
    ( HowToCheck (..)
    , SubmitTerms (..)
    , Waiting
    , realWaiting
    , submitBundleWaiting
    )
import Cardano.Wallet.Tools.Wallet.Passphrase (variableRefusal)
import Cardano.Wallet.Tools.Wallet.Receipt
    ( Receipt (..)
    , renderReceipt
    )
import Cardano.Wallet.Tools.Wallet.Settings
    ( SignerSource
    , confirmTimeoutSetting
    , providerSettingsParser
    , signerSourceParser
    )
import Cardano.Wallet.Tools.Wallet.Signer
    ( describeSigner
    , openSigner
    , resolveSigner
    )
import Control.Exception (IOException, try)
import Control.Monad (forM, unless, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except
    ( ExceptT (..)
    , runExceptT
    , throwE
    )
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.Char (isControl, toLower)
import Data.List (intercalate)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Lens.Micro ((^.))
import OptEnvConf
    ( Parser
    , checkMapEither
    , example
    , help
    , long
    , many
    , metavar
    , option
    , optional
    , reader
    , setting
    , str
    , switch
    , value
    )
import System.Directory (doesPathExist)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO
    ( BufferMode (NoBuffering)
    , hClose
    , hFlush
    , hGetLine
    , hPutStr
    , hPutStrLn
    , hSetBuffering
    , stderr
    )
import System.IO.Error (isAlreadyExistsError)
import System.Posix.Files (createLink, removeLink)
import System.Posix.IO
    ( OpenMode (ReadWrite, WriteOnly)
    , creat
    , defaultFileFlags
    , exclusive
    , fdToHandle
    , nofollow
    , openFd
    )
import System.Posix.Process (getProcessID)

-- | Who pays, and how the payment is signed.
data SendTarget
    = -- | the wallet of a signing key, which signs and sends
      ToChain SignerSource
    | -- | a wallet held elsewhere: the file to write the bundle to, and its address
      ToBundle FilePath String
    deriving stock (Eq, Show)

-- | What @send@ was asked to do.
data SendOptions = SendOptions
    { sendRecipients :: [String]
    -- ^ one line each, as written
    , sendYes :: Bool
    -- ^ go on without asking
    , sendTarget :: SendTarget
    , sendProvider :: ProviderSettings
    , sendConfirmSeconds :: Int
    }
    deriving stock (Eq, Show)

-- | The status of a refusal of @send@ itself.
sendRefused :: Int
sendRefused = 27

-- | The settings @send@ reads, from the shared group.
sendParser :: Parser SendOptions
sendParser =
    SendOptions
        <$> checkMapEither
            ( \case
                [] -> Left "--to RECIPIENT is needed, once for each recipient"
                recipients -> Right recipients
            )
            ( many
                ( setting
                    [ option
                    , long "to"
                    , reader str
                    , metavar "RECIPIENT"
                    , help
                        "Who is paid, at least one, once for each: ADDRESS AMOUNT ada (up to six decimals) or lovelace, then any tokens as + QUANTITY POLICY.NAME in hex, and anything send itself refuses ends with status 27: nothing was signed, sent or written, and it pays from plain outputs and outputs holding tokens, leaving alone every output that carries a reference script or a datum"
                    , example "'addr_test1... 5 ada + 3 POLICYHEX.NAMEHEX'"
                    ]
                )
            )
        <*> setting
            [ switch True
            , long "yes"
            , value False
            , help
                "Go on without asking on the terminal; without it and with no terminal send refuses"
            ]
        <*> target
        <*> providerSettingsParser
        <*> confirmTimeoutSetting
            "check the transaction named in the receipt on the chain before sending the payment again"
  where
    target =
        checkMapEither chosen $
            (,,)
                <$> optional bundleFile
                <*> optional fromAddress
                <*> optional signerSourceParser
    chosen = \case
        (Just file, Just from, _) -> Right (ToBundle file from)
        (Just _, Nothing, _) ->
            Left
                "--bundle needs --from ADDRESS, the address of the wallet that pays"
        (Nothing, Just _, _) ->
            Left
                "--from is for --bundle: with a signing key the wallet is the address of the key"
        (Nothing, Nothing, Just signer) -> Right (ToChain signer)
        (Nothing, Nothing, Nothing) ->
            Left
                "name who signs: --signing-key-vault FILE or --signing-key FILE, or write a bundle with --bundle FILE --from ADDRESS"
    bundleFile =
        setting
            [ option
            , long "bundle"
            , reader str
            , metavar "FILE"
            , help
                "Write a bundle for sign and submit to FILE, which must not exist, and open no vault: version 2 carrying the transactions that produced the inputs, or version 1 when they cannot be read; it needs --from"
            ]
    fromAddress =
        setting
            [ option
            , long "from"
            , reader str
            , metavar "ADDRESS"
            , help
                "The address of the wallet that pays, whose key hash is the signer of the bundle"
            ]

-- | How a run stops short of its end.
data End
    = -- | the command's own refusal, with its words
      Refused String
    | -- | a payment the wallet cannot cover: the refusal, and the lines that
      -- say where the wallet's ada is
      RefusedShort String [String]
    | -- | submit's outcome, already told
      Ended ExitCode

{- | Perform the command and say how it ended: the label starts its lines on
standard error, the variables are the names of the development passphrase
variable the program reads.
-}
runSend
    :: String -> [String] -> ChainBackend -> SendOptions -> IO ExitCode
runSend = runSendWith signerFromKey

{- | The same, with the signer made of the opened key by the function given:
a test hands it one that counts the signatures it is asked for.
-}
runSendWith
    :: (OpenedKey -> Signer IO)
    -> String
    -> [String]
    -> ChainBackend
    -> SendOptions
    -> IO ExitCode
runSendWith = runSendWaiting realWaiting

{- | The same, the wait for the sent transaction taking its clock and its
sleep from the record given: a test hands it a clock it moves itself.
-}
runSendWaiting
    :: Waiting
    -> (OpenedKey -> Signer IO)
    -> String
    -> [String]
    -> ChainBackend
    -> SendOptions
    -> IO ExitCode
runSendWaiting waiting signerOf label variables backend options =
    runExceptT run >>= \case
        Right () -> pure ExitSuccess
        Left (Refused why) -> say why >> pure (ExitFailure sendRefused)
        Left (RefusedShort why held) ->
            mapM_ say (why : held) >> pure (ExitFailure sendRefused)
        Left (Ended code) -> pure code
  where
    say message = hPutStrLn stderr (label <> ": " <> message)
    refuse = throwE . Refused
    provider = chainProvider backend
    settings = sendProvider options
    magic = koiosMagic settings

    run :: ExceptT End IO ()
    run = do
        recipients <-
            either refuse pure . forM (sendRecipients options) $ \line ->
                first
                    ( \why ->
                        "cannot read the recipient " <> show line <> ": " <> why
                    )
                    (parseRecipient line)
        from <- case sendTarget options of
            ToBundle file address -> do
                exists <- liftIO (doesPathExist file)
                when exists . refuse $ "the bundle file exists: " <> file
                wallet <-
                    either refuse pure . first (walletWords address) $
                        parseAddress address
                pure (Just wallet)
            ToChain _ -> pure Nothing
        agreeOnNetwork
            (map recipientAddress recipients <> maybe [] pure from)
        (wallet, key) <- case (sendTarget options, from) of
            (ToChain source, _) -> do
                resolved <-
                    ExceptT $
                        either
                            (fmap (Left . Refused) . variableRefusal variables)
                            (pure . Right)
                            (resolveSigner magic source)
                (opened, used) <-
                    ExceptT (first (Refused . T.unpack) <$> openSigner resolved)
                liftIO . say $ "signing with " <> describeSigner used
                address <-
                    maybe
                        (refuse "the signing key gives no address")
                        pure
                        (enterpriseAddr magic (verificationKey opened))
                pure (address, Just opened)
            (ToBundle _ _, Just address) -> pure (address, Nothing)
            (ToBundle _ _, Nothing) -> refuse "the wallet address is missing"
        outputs <-
            ExceptT . fmap (first (readFailed "the outputs of the wallet")) $
                walletOutputs provider magic wallet
        parameters <-
            ExceptT . fmap (first (readFailed "the protocol parameters")) $
                protocolParameters provider magic
        payment <-
            either (throwE . refusedPayment outputs) pure $
                buildPayment parameters wallet outputs recipients
        liftIO $
            mapM_
                (TIO.hPutStrLn stderr . ((T.pack label <> ": ") <>))
                (paymentSummary payment)
        unless (sendYes options) (confirm (sendTarget options))
        let tx = mkBasicTx (paymentBody payment)
            identity = bodyIdentity tx
            spent =
                [ hashToBytes (extractHash txid)
                | TxIn (TxId txid) _ <-
                    Set.toList (paymentBody payment ^. inputsTxBodyL)
                ]
            plain =
                Bundle
                    { bundleCommand = "send"
                    , bundleNetworkMagic = magic
                    , bundleStateToken = Nothing
                    , bundleSigners = addressText wallet :| []
                    , bundleTransactions =
                        BundleTransaction
                            { bundleTxIdentity = identity
                            , bundleTxEnvelope = transactionEnvelope tx
                            , bundleTxDeadline = bodyDeadline tx
                            , bundleTxEffects = paymentSummary payment
                            }
                            :| []
                    , bundleProducers = Nothing
                    }
        carried <- case sendTarget options of
            ToBundle _ _ -> do
                served <- liftIO (producersOf provider magic spent)
                let candidate =
                        (\producers -> plain{bundleProducers = Just producers})
                            <$> served
                    judged = do
                        carriedBundle <- candidate
                        case bundleRefusals carriedBundle of
                            [] -> Right carriedBundle
                            why : _ -> Left (T.pack (renderBundleRefusal why))
                    wrongNetwork =
                        either
                            (const [])
                            (filter isNetworkRefusal . bundleRefusals)
                            candidate
                unless (null wrongNetwork)
                    . refuse
                    $ intercalate
                        "; "
                        (map renderBundleRefusal wrongNetwork)
                case judged of
                    Right accepted -> pure accepted
                    Left why -> do
                        liftIO . say $
                            "the bundle is version 1: the producers of the inputs are not carried, "
                                <> oneLine why
                        pure plain
            ToChain _ -> pure plain
        let bundle = carried
            bytes = encodeBundle bundle
        case (sendTarget options, key) of
            (ToBundle file _, _) -> do
                ExceptT (first Refused <$> writeNew file bytes)
                liftIO . say $ "wrote the bundle " <> file
                liftIO (putStrLn (hexText identity))
            (ToChain _, Just opened) -> do
                witnesses <-
                    ExceptT . fmap (first (Refused . renderSignRefusal)) $
                        bundleWitnesses (signerOf opened) bundle
                outcome <-
                    liftIO
                        . submitBundleWaiting waiting CheckOnTheChain backend terms bytes
                        $ map snd witnesses
                case outcome of
                    Left why -> refuse why
                    Right (_, ExitSuccess) -> liftIO (putStrLn (hexText identity))
                    Right (receipt, code) -> do
                        liftIO $ do
                            BS.putStr (renderReceipt receipt)
                            mapM_ (say . T.unpack) (receiptReason receipt)
                        throwE (Ended code)
            (ToChain _, Nothing) -> refuse "there is no key to sign with"

    terms =
        SubmitTerms
            { termsMagic = magic
            , termsConfirmSeconds = sendConfirmSeconds options
            }

    walletWords address why =
        "cannot read the wallet address " <> show address <> ": " <> why

    readFailed what why =
        Refused ("cannot read " <> what <> ": " <> T.unpack why)

    -- the settings, the provider and every address named: one network
    agreeOnNetwork :: [Addr] -> ExceptT End IO ()
    agreeOnNetwork addresses = do
        served <- liftIO (servedNetwork provider magic)
        let agreed = case served of
                Right n -> n == fromIntegral magic
                Left _ -> False
            wrongKind =
                [ address
                | address <- addresses
                , networkOf address /= networkOfMagic magic
                ]
            facts =
                [ "the settings select network " <> show magic
                , either
                    ( \why ->
                        "the provider cannot establish its network ("
                            <> T.unpack why
                            <> ")"
                    )
                    (\n -> "the provider serves network " <> show n)
                    served
                ]
                    <> [ "the address "
                        <> T.unpack (addressText address)
                        <> " is of the "
                        <> kindOf address
                       | address <- wrongKind
                       ]
        unless (agreed && null wrongKind) . refuse $
            "the networks differ: " <> intercalate ", " facts

    confirm target = do
        let (done, question) = case target of
                ToBundle _ _ -> ("written", "Write the bundle? [y/N] ")
                ToChain _ -> ("signed or sent", "Sign and send? [y/N] ")
        answer <- liftIO (askOnTerminal question)
        case answer of
            NoTerminal ->
                refuse $
                    "there is no terminal to ask on, and nothing was "
                        <> done
                        <> ": give --yes to go on without asking"
            Declined ->
                refuse ("declined: nothing was " <> done)
            Agreed -> pure ()

networkOf :: Addr -> Network
networkOf = \case
    Addr network _ _ -> network
    AddrBootstrap _ -> Mainnet

kindOf :: Addr -> String
kindOf address = case networkOf address of
    Mainnet -> "main network"
    Testnet -> "test network"

-- | Why no payment was built, with what is missing.
renderRefusal :: PaymentRefusal -> String
renderRefusal = \case
    NoRecipients -> "there is nobody to pay"
    NonPositiveRequest address ->
        "a recipient asks for less than nothing: "
            <> T.unpack (addressText address)
    Insufficient shortfall ->
        "the wallet cannot cover the payment: "
            <> intercalate "; " (parts shortfall)
  where
    parts s =
        [ "short by "
            <> T.unpack (renderAda (shortfallAda s))
            <> if shortfallAdded s > 0
                then
                    " ("
                        <> T.unpack (renderAda (shortfallAdded s))
                        <> " of it is the minimum ada of the outputs and the fee)"
                else ""
        | shortfallAda s > 0
        ]
            <> [ "short by "
                <> show quantity
                <> " of "
                <> T.unpack (renderAsset policy name)
               | ((policy, name), quantity) <- Map.toList (shortfallTokens s)
               ]
            <> [ "the wallet holds none of "
                <> T.unpack (renderAsset policy name)
                <> " in outputs it can spend"
               | (policy, name) <- Set.toList (shortfallUnknown s)
               ]

-- | What the person said when asked.
data Answer = NoTerminal | Declined | Agreed

{- | Ask on the terminal of the process, and read one line: yes, in any
capitals, agrees; anything else, an empty line and the end of the input
included, declines.
-}
askOnTerminal :: String -> IO Answer
askOnTerminal question =
    try (openFd "/dev/tty" ReadWrite defaultFileFlags >>= fdToHandle) >>= \case
        Left (_ :: IOException) -> pure NoTerminal
        Right terminal -> do
            hSetBuffering terminal NoBuffering
            hPutStr terminal question
            hFlush terminal
            line <- try (hGetLine terminal) :: IO (Either IOException String)
            hClose terminal
            pure $ case line of
                Right typed
                    | map toLower (trim typed) `elem` ["y", "yes"] -> Agreed
                _ -> Declined
  where
    trim =
        reverse
            . dropWhile (`elem` (" \t\r" :: String))
            . reverse
            . dropWhile (`elem` (" \t" :: String))

{- | Write a file that is not there, whole or not at all: the bytes go to a
file of their own beside it, which is linked to the name only when it is
complete and when nothing is at the name; whatever happens, the file of
their own is gone, so a refusal leaves nothing behind.
-}
writeNew :: FilePath -> BS.ByteString -> IO (Either String ())
writeNew path bytes = do
    process <- getProcessID
    let partial =
            takeDirectory path
                </> ("." <> takeFileName path <> "." <> show process <> ".partial")
        cannot = Left ("the bundle file cannot be written: " <> path)
        -- only the file this call made is removed
        removed = void (try (removeLink partial) :: IO (Either IOException ()))
    created <-
        try
            ( openFd
                partial
                WriteOnly
                defaultFileFlags
                    { exclusive = True
                    , creat = Just 0o644
                    , nofollow = True
                    }
            )
    case created of
        Left (_ :: IOException) -> pure cannot
        Right fd -> do
            written <-
                try $ do
                    handle <- fdToHandle fd
                    BS.hPut handle bytes
                    hClose handle
                    createLink partial path
            removed
            pure $ case written of
                Right () -> Right ()
                Left e
                    | isAlreadyExistsError e ->
                        Left ("the bundle file exists: " <> path)
                    | otherwise -> cannot

{- | A reason on one line: whatever a provider put in it, a line break or a
control character is a space, and runs of spaces are one.
-}
oneLine :: T.Text -> String
oneLine =
    T.unpack
        . T.unwords
        . T.words
        . T.map (\c -> if isControl c then ' ' else c)

{- | A payment that was not built: the refusal in words, and for a shortfall
the lines that say where the wallet's ada is, grouped as the selection sees
the outputs.
-}
refusedPayment
    :: Map.Map TxIn (TxOut ConwayEra) -> PaymentRefusal -> End
refusedPayment outputs refusal = case refusal of
    Insufficient _ ->
        RefusedShort
            (renderRefusal refusal)
            (map T.unpack (renderHoldings (holdings outputs)))
    _ -> Refused (renderRefusal refusal)
