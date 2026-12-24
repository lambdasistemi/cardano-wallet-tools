{- |
Module      : Cardano.Wallet.Tools.Wallet.Command.Sign
Description : @sign@: one detached witness per transaction of a bundle
License     : Apache-2.0

The offline signer. The rule set, when there is one, is read, then the
bundle is read and checked, the rules are applied to every transaction,
the network and the passphrase variable are weighed, and the signer is
read without opening it: a key file is checked whole, a vault by its
header and by the address the context layer records for it. Every witness
path is checked free, what each transaction pays is shown, and last comes
the block that says what is about to be signed. Only then is a vault
opened, and its key is checked before anything is announced or signed.
The witnesses are written exclusively, one file per transaction, named by
its identity. A refusal leaves no file behind.
-}
module Cardano.Wallet.Tools.Wallet.Command.Sign
    ( SignOptions (..)
    , signParser
    , runSign
    , runSignWith
    ) where

import Cardano.Wallet.Tools.Cli.Vault (SignerUsed (..))
import Cardano.Wallet.Tools.Ledger.Address
    ( enterpriseAddress
    , keyHashOfVerificationKey
    )
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , BundleTransaction (..)
    , bundleRefusals
    , decodeBundle
    , networkMagicMismatch
    , renderBundleRefusal
    )
import Cardano.Wallet.Tools.Ledger.Envelope
    ( encodeTextEnvelope
    , witnessEnvelope
    )
import Cardano.Wallet.Tools.Ledger.LocalOverlay
    ( joinedLocal
    , refuseForeignPayers
    , refuseUncommittedSigner
    )
import Cardano.Wallet.Tools.Ledger.Names (namesOf)
import Cardano.Wallet.Tools.Ledger.Rules
    ( evaluateBundle
    , identityLine
    , renderBundleRulesRefusal
    , renderTransactionReport
    )
import Cardano.Wallet.Tools.Ledger.SignBundle
    ( bundleWitnesses
    , checkSignerListed
    , renderNoMatchingSigner
    , renderSignRefusal
    , signerView
    , signingEntry
    )
import Cardano.Wallet.Tools.Sign (Signer)
import Cardano.Wallet.Tools.Vault.Payload
    ( IdentitySelector (..)
    , OpenedKey
    , signerFromKey
    , verificationKey
    )
import Cardano.Wallet.Tools.Wallet.BeforeSigning
    ( Expectation (..)
    , Facts (..)
    , KeyFacts (..)
    , beforeSigning
    , expectationOf
    , listedAmong
    , onOneLine
    , openedOtherKey
    , signingPrompt
    , unlistedExpected
    )
import Cardano.Wallet.Tools.Wallet.Context
    ( ContextSettings
    , absolutePath
    )
import Cardano.Wallet.Tools.Wallet.Passphrase (variableRefusal)
import Cardano.Wallet.Tools.Wallet.RulePackage
    ( Applied (..)
    , prepareRules
    )
import Cardano.Wallet.Tools.Wallet.Settings
    ( RuleSetting
    , SignerSource
    , bundleFile
    , localOverlayFile
    , networkMagicSetting
    , rulesWithLocalOverlay
    , signerSourceParser
    , witnessDirectory
    )
import Cardano.Wallet.Tools.Wallet.Signer
    ( SignerRead (..)
    , describeSigner
    , readSigner
    , resolveSigner
    , unlockSigner
    )
import Cardano.Wallet.Tools.Wallet.WitnessName (witnessFileName)
import Cardano.Wallet.Tools.Wallet.Witnesses (writeWitnessFiles)
import Control.Exception (IOException, try)
import Control.Monad (forM_, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except
    ( ExceptT (..)
    , except
    , runExceptT
    , throwE
    )
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.List.NonEmpty (NonEmpty (..), toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Word (Word32)
import OptEnvConf (Parser, optional)
import System.FilePath (takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Error (tryIOError)
import System.Posix.Files (getSymbolicLinkStatus)

-- | What @sign@ was asked to do.
data SignOptions = SignOptions
    { signBundlePath :: FilePath
    -- ^ the bundle file
    , signWitnessDirectory :: Maybe FilePath
    -- ^ where the witness files go; the directory of the bundle otherwise
    , signSigner :: SignerSource
    -- ^ the key, in a vault or a file
    , signNetworkMagic :: Maybe Word32
    -- ^ the network the command is told it is on, when it is told
    , signRules :: Maybe RuleSetting
    -- ^ the rule set package the transactions must satisfy, and its pin
    , signLocalOverlay :: Maybe FilePath
    -- ^ the signer's own overlay, joined to the package's
    , signContext :: ContextSettings
    -- ^ the signer's context layer
    }
    deriving stock (Eq, Show)

-- | The settings @sign@ reads, from the shared group.
signParser :: Parser SignOptions
signParser =
    ( \bundle out signer magic (context, rules, local) ->
        SignOptions bundle out signer magic rules local context
    )
        <$> bundleFile
        <*> witnessDirectory
        <*> signerSourceParser
        <*> optional networkMagicSetting
        <*> rulesWithLocalOverlay localOverlayFile

{- | Sign the bundle and write the witnesses; the paths written, in the
order of the transactions, or the refusal. Standard error carries the
signer's view and the signer that was used; the label starts its lines.
-}
runSign
    :: String -> [String] -> SignOptions -> IO (Either Text [FilePath])
runSign = runSignWith signerFromKey

{- | 'runSign' with the signer that the opened key becomes given: the only
place a signature is computed, so a test can pass one that counts its
calls.
-}
runSignWith
    :: (OpenedKey -> Signer IO)
    -> String
    -> [String]
    -> SignOptions
    -> IO (Either Text [FilePath])
runSignWith signerOf label variables options = runExceptT $ do
    Applied applied context file own overlay vaults <-
        ExceptT $
            prepareRules
                (\_ _ -> pure ())
                label
                (signContext options)
                (signRules options)
                (signLocalOverlay options)
    let rules = maybe id joinedLocal overlay . snd <$> applied
    bytes <-
        ExceptT . fmap (first (const unreadable)) $
            tryIOError (BS.readFile (signBundlePath options))
    bundle <-
        except (first (T.pack . renderBundleRefusal) (decodeBundle bytes))
    case bundleRefusals bundle of
        [] -> pure ()
        refusals -> throwE (refusalLines (map renderBundleRefusal refusals))
    let magic = bundleNetworkMagic bundle
    forM_ (signNetworkMagic options) $ \given ->
        when (given /= magic) . throwE $
            T.pack (networkMagicMismatch given magic)
                <> foldMap (const "; rules not evaluated") rules
    reports <- case applied of
        Nothing -> pure []
        Just (pin, used) ->
            case evaluateBundle (maybe id joinedLocal overlay used) bundle of
                Right found -> pure found
                Left refusal -> do
                    -- the view is not reached: name the package here
                    liftIO . mapM_ (TIO.hPutStrLn stderr) $
                        [identityLine pin used, context]
                    throwE
                        . refusalLines
                        . map T.unpack
                        $ renderBundleRulesRefusal refusal
    resolved <-
        ExceptT
            . either
                (fmap (Left . noWitness . T.pack) . variableRefusal variables)
                (pure . Right)
            $ resolveSigner magic (signSigner options)
    let signers = bundleSigners bundle
        namesAmong = namesOf (snd <$> applied) overlay
        -- the names of an address outside a row of the view: no place
        -- among the signers follows them
        unplaced = namesAmong ("" :| [])
        -- what a key must be before it signs
        accept key = do
            except . first (T.pack . renderNoMatchingSigner) $
                checkSignerListed bundle (verificationKey key)
            let signingHash =
                    keyHashOfVerificationKey (verificationKey key)
                checked refusal against = forM_ against $ \declared ->
                    except $
                        maybe
                            (Left "the signing key is not an Ed25519 key")
                            (`refusal` declared)
                            signingHash
            checked refuseUncommittedSigner own
            checked (refuseForeignPayers . pure) file
        addressOfKey key =
            except
                . maybe (Left "the signing key is not an Ed25519 key") Right
                $ enterpriseAddress magic (verificationKey key)
    -- everything that needs no passphrase
    signer <- ExceptT (first noWitness <$> readSigner resolved)
    (keyFacts, locked) <- case signer of
        KeyRead key path -> do
            accept key
            address <- addressOfKey key
            pure (PlainKey path address, Nothing)
        VaultRead path _ selector _ -> do
            absolute <- liftIO (absolutePath path)
            let asked = (\(IdentitySelector name) -> name) <$> selector
                expectation = expectationOf vaults absolute asked
            case expectation of
                Expected address
                    | not (listedAmong signers address) ->
                        throwE (unlistedExpected unplaced path address)
                _ -> pure ()
            pure
                ( SealedKey path asked expectation
                , Just (absolute, expectation)
                )
    let directory =
            fromMaybe
                (takeDirectory (signBundlePath options))
                (signWitnessDirectory options)
        planned =
            [ directory </> witnessFileName (bundleTxIdentity tx)
            | tx <- toList (bundleTransactions bundle)
            ]
    forM_ planned $ \path -> do
        taken <- lift (pathTaken path)
        when taken . throwE $
            "the witness file already exists: " <> T.pack path
    let facts =
            Facts
                { factsTransactions =
                    map bundleTxIdentity (toList (bundleTransactions bundle))
                , factsMagic = magic
                , factsRules = applied
                , factsKey = keyFacts
                , factsNames = namesAmong signers
                , factsWitnesses =
                    if null directory then "." else directory
                }
    liftIO . mapM_ writeViewLine $
        signerView applied context overlay bundle
            <> concatMap renderTransactionReport reports
            <> beforeSigning facts
    (key, used) <-
        ExceptT
            (first noWitness <$> unlockSigner (signingPrompt facts) signer)
    -- the checks of a vault's key, which only now is there
    forM_ locked $ \(absolute, shown) -> case used of
        KeyFileUsed _ -> pure ()
        VaultUsed path identity -> do
            held <- addressOfKey key
            -- the record matched before, else that of the opened label
            let expected = case shown of
                    Unknown _ -> expectationOf vaults absolute identity
                    matched -> matched
            case expected of
                Expected address
                    | not (listedAmong (held :| []) address) ->
                        throwE (openedOtherKey unplaced path address held)
                _ -> pure ()
            accept key
    let entry = signingEntry bundle (verificationKey key)
        signing =
            label <> ": signing with " <> map onOneLine (describeSigner used)
    liftIO . hPutStrLn stderr $
        signing <> foldMap ((", " <>) . T.unpack) entry
    witnesses <-
        ExceptT . fmap (first (T.pack . renderSignRefusal)) $
            bundleWitnesses (signerOf key) bundle
    ExceptT . writeWitnessFiles directory $
        zip
            planned
            [pure (encodeTextEnvelope (witnessEnvelope w)) | (_, w) <- witnesses]
  where
    unreadable = "cannot read the bundle file: " <> T.pack (signBundlePath options)
    refusalLines = T.pack . foldr1 (\a b -> a <> "\n" <> label <> ": " <> b)
    noWitness refusal = refusal <> "; no witness written"

{- | A line of the view on standard error, as UTF-8 bytes. The view writes
names and labels that may be outside ASCII, which the encoding of the C
locale cannot write; the process would stop there, with the view cut short.
-}
writeViewLine :: Text -> IO ()
writeViewLine line =
    BS.hPut stderr (TE.encodeUtf8 (line <> "\n"))

-- | Whether anything is at the path, a symbolic link included.
pathTaken :: FilePath -> IO Bool
pathTaken path =
    either (\(_ :: IOException) -> False) (const True)
        <$> try (getSymbolicLinkStatus path)
