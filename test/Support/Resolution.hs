{-# LANGUAGE DataKinds #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}

{- |
Module      : Support.Resolution
Description : Producers and oracles for the bundle v2 specs
License     : Apache-2.0

Everything a v2 spec compares against is obtained from a producer, never
typed beside the assertion: transactions are built with the ledger, a
bundle is written as JSON by this module and not by the codec under
test, transaction identities are the ledger's own ids or an independent
blake2b-256 of the bytes, the names of the checks are listed here once,
the treasury script and the order script are read from the files of the
rule set, and the asset-flow rows come from the graph library's own
renderer over what the ledger decodes.
-}
module Support.Resolution
    ( -- * The check names
      CheckName (..)
    , checkName
    , producerChecks
    , tableOrder
    , linesNamed
    , namesOf
    , namesOfProgram
    , refusalsOf

      -- * Transactions
    , produces
    , producesWithReturn
    , producesAtFee
    , hexBytes
    , References (..)
    , noReferences
    , spendsOnly
    , targetOf
    , outRef
    , unknownRef
    , fundingN
    , refText
    , invalidated
    , NonCanonical (..)
    , nonCanonical

      -- * Entries and bundles
    , Entry (..)
    , honestEntry
    , entryRecording
    , wrongIdentity
    , bundleJson
    , bundleJsonV1
    , withBundle
    , writeValue
    , Stage (..)

      -- * Running the programs
    , checkStage
    , signStage
    , vaultArgs
    , signedWitnesses
    , rulesEnv

      -- * The scripts of the rule set
    , treasuryHash
    , orderScript
    , treasuryOutput
    , orderOutput
    , orderDatum
    , keyOutput
    , byronTxOut
    , writeProbeOn
    , scriptOutputAt

      -- * Rule sets
    , selfSwapRules
    , writeProbe
    , probeMessage
    , parentOutputAt

      -- * The asset-flow oracle
    , resolvedAssetFlow
    ) where

import Cardano.Crypto.Hash (hashFromBytes, hashToBytes, hashWith)
import Cardano.Crypto.Hash.Blake2b (Blake2b_256)
import Cardano.Ledger.Address (Addr (..))
import Cardano.Ledger.Api.Scripts.Data
    ( Data (..)
    , Datum (..)
    , dataToBinaryData
    )
import Cardano.Ledger.Api.Tx (IsValid (..), bodyTxL, isValidTxL)
import Cardano.Ledger.Api.Tx.Body
    ( collateralInputsTxBodyL
    , collateralReturnTxBodyL
    , feeTxBodyL
    , outputsTxBodyL
    , referenceInputsTxBodyL
    )
import Cardano.Ledger.Api.Tx.Out (TxOut, datumTxOutL, mkBasicTxOut)
import Cardano.Ledger.BaseTypes
    ( Network (Testnet)
    , StrictMaybe (..)
    , TxIx (..)
    )
import Cardano.Ledger.Binary (serialize')
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (eraProtVerHigh)
import Cardano.Ledger.Credential
    ( Credential (..)
    , StakeReference (..)
    )
import Cardano.Ledger.Hashes
    ( EraIndependentTxBody
    , SafeHash
    , ScriptHash (..)
    , unsafeMakeSafeHash
    )
import Cardano.Ledger.Mary.Value (MaryValue (..))
import Cardano.Ledger.TxIn (TxId (..), TxIn (..))
import Cardano.Tx.Graph.Emit (EmitFormat (..), emit, serialize)
import Cardano.Tx.View (ViewName (..), renderView)
import Cardano.Tx.View.AssetFlow (parseTxIdHex)
import Data.Aeson
    ( Value (..)
    , eitherDecodeStrict
    , encode
    , object
    , (.=)
    )
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BSL
import Data.Foldable (toList)
import Data.List (isPrefixOf, isSuffixOf, sortOn, stripPrefix)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Sequence.Strict qualified as StrictSeq
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Lens.Micro ((&), (.~), (^.))
import PlutusCore.Data qualified as PLC
import Support.Ledger
    ( ConwayTx
    , addressOf
    , bodyBytesOf
    , bodyDeadlineOf
    , fixedKey
    , fixedSigner
    , flippedIdentity
    , hexOf
    , identityOf
    , magic
    , spendingBody
    , txInHex
    , txOf
    )
import Support.Offline
    ( cwtWith
    , passphraseFile
    , secretText
    , skeyEnvelope
    , writeVaultOf
    )
import Support.Rules (RuleSpec (..), byronAddress, noRules)
import Support.Vault (withTempDir)
import Support.Wallet (Run)
import System.Directory (listDirectory)
import System.FilePath ((</>))

-- * The check names

{- | The checks a version 2 bundle adds, once, in the order of the table of
the specification.
-}
data CheckName
    = ProducerEnvelope
    | ProducerIdentity
    | DuplicateProducer
    | ConflictingProducer
    | MissingProducer
    | ForwardDependency
    | OutputIndex
    | CollateralReturn
    | ExtraneousProducer
    deriving stock (Eq, Show, Enum, Bounded)

-- | The name a refusal of the check starts with, before its colon.
checkName :: CheckName -> String
checkName = \case
    ProducerEnvelope -> "producer-envelope"
    ProducerIdentity -> "producer-identity"
    DuplicateProducer -> "duplicate-producer"
    ConflictingProducer -> "conflicting-producer"
    MissingProducer -> "missing-producer"
    ForwardDependency -> "forward-dependency"
    OutputIndex -> "output-index"
    CollateralReturn -> "collateral-return"
    ExtraneousProducer -> "extraneous-producer"

-- | Every check, in the order of the table.
producerChecks :: [CheckName]
producerChecks = [minBound .. maxBound]

-- | The checks in the order of the table, whatever order they come in.
tableOrder :: [CheckName] -> [CheckName]
tableOrder = sortOn fromEnum

-- | The lines of a run's standard error that start with the name.
linesNamed :: CheckName -> Run' -> [String]
linesNamed name run =
    filter ((checkName name <> ":") `isPrefixOf`) (lines run)

-- | A run's standard error, as the text the lines are read from.
type Run' = String

{- | The names the lines of a standard error start with, in order, each
line once: the text before its first colon.
-}
namesOf :: String -> [String]
namesOf err = [takeWhile (/= ':') line | line <- lines err]

{- | The same for the standard error of a command that writes the program
name before the first line of a refusal, as an error of its own: the name
of the check follows it.
-}
namesOfProgram :: String -> [String]
namesOfProgram err = [takeWhile (/= ':') line | line <- unprefixed err]

{- | Every refusal a command that wraps them wrote, one string each: the
lines without the program name, and a line that joins refusals with a
semicolon split into them.
-}
refusalsOf :: String -> [String]
refusalsOf = concatMap splitOnSemicolon . unprefixed
  where
    splitOnSemicolon line = case breakOn line of
        (before, Nothing) -> [before]
        (before, Just rest) -> before : splitOnSemicolon rest
    breakOn [] = ([], Nothing)
    breakOn (';' : ' ' : rest) = ([], Just rest)
    breakOn (c : rest) = let (b, r) = breakOn rest in (c : b, r)

{- | The lines of a standard error, without the program prefix some
commands put before each.
-}
unprefixed :: String -> [String]
unprefixed = map (stripPrefix' "cwt: ") . lines
  where
    stripPrefix' p l = fromMaybe l (stripPrefix p l)

-- * Transactions

-- | The outputs paid to a key.
keyOutput :: Integer -> TxOut ConwayEra
keyOutput lovelace =
    mkBasicTxOut
        (addressOf fixedKey)
        (MaryValue (Coin lovelace) mempty)

-- | An output locked by the script of the given 28 bytes.
scriptOutputAt :: ByteString -> Integer -> TxOut ConwayEra
scriptOutputAt hash lovelace =
    mkBasicTxOut
        ( Addr
            Testnet
            ( ScriptHashObj
                ( ScriptHash
                    ( fromMaybe
                        (error "Support.Resolution: not a script hash")
                        (hashFromBytes hash)
                    )
                )
            )
            StakeRefNull
        )
        (MaryValue (Coin lovelace) mempty)

-- | A transaction that spends the n-th funding and pays the outputs given.
produces :: Int -> [TxOut ConwayEra] -> ConwayTx
produces n outputs =
    txOf
        ( spendingBody fixedKey [fundingN n] 5000
            & outputsTxBodyL .~ StrictSeq.fromList outputs
        )

{- | The same, with a collateral return: the output that would exist at
the index one past the last.
-}
producesWithReturn
    :: Int -> [TxOut ConwayEra] -> TxOut ConwayEra -> ConwayTx
producesWithReturn n outputs returned =
    txOf
        ( spendingBody fixedKey [fundingN n] 5000
            & outputsTxBodyL .~ StrictSeq.fromList outputs
            & collateralReturnTxBodyL .~ SJust returned
        )

-- | The same, paying the fee given.
producesAtFee :: Int -> Integer -> [TxOut ConwayEra] -> ConwayTx
producesAtFee n fee outputs =
    txOf
        ( spendingBody fixedKey [fundingN n] 5000
            & outputsTxBodyL .~ StrictSeq.fromList outputs
            & feeTxBodyL .~ Coin fee
        )

-- | The references of a signing target, by position.
data References = References
    { spendingRefs :: [TxIn]
    , collateralRefs :: [TxIn]
    , referenceRefs :: [TxIn]
    }

noReferences :: References
noReferences = References [] [] []

-- | References that only spend.
spendsOnly :: [TxIn] -> References
spendsOnly refs = noReferences{spendingRefs = refs}

{- | A signing target with the references given, paying the fixed key and
the outputs given when there are any.
-}
targetOf :: References -> [TxOut ConwayEra] -> ConwayTx
targetOf References{..} outputs =
    txOf
        ( spendingBody fixedKey spendingRefs 5000
            & collateralInputsTxBodyL .~ Set.fromList collateralRefs
            & referenceInputsTxBodyL .~ Set.fromList referenceRefs
            & outputsTxBodyL
                .~ ( if null outputs
                        then StrictSeq.singleton (keyOutput 20_000_000)
                        else StrictSeq.fromList outputs
                   )
        )

-- | The reference to the n-th output of a transaction.
outRef :: ConwayTx -> Int -> TxIn
outRef tx n = TxIn (TxId (safeOf (identityOf tx))) (TxIx (fromIntegral n))

-- | The n-th funding reference, distinct for every n.
fundingN :: Int -> TxIn
fundingN n =
    TxIn
        (TxId (safeOf (BC.pack (replicate 28 (toEnum 102) <> pad (show n)))))
        (TxIx 0)
  where
    pad s = replicate (4 - length s) (toEnum 48) <> s

-- | A reference as a refusal and a graph spell it: the id, a hash, the index.
refText :: TxIn -> String
refText ref@(TxIn _ (TxIx n)) = txInHex ref <> "#" <> show n

-- | A reference to a transaction nothing in a bundle carries.
unknownRef :: Int -> TxIn
unknownRef n = fundingN (100 + n)

safeOf :: ByteString -> SafeHash EraIndependentTxBody
safeOf bytes =
    unsafeMakeSafeHash
        ( fromMaybe
            (error "Support.Resolution: not a 32-byte hash")
            (hashFromBytes bytes)
        )

-- | The same transaction with its validity flag false: other bytes, one body.
invalidated :: ConwayTx -> ConwayTx
invalidated tx = tx & isValidTxL .~ IsValid False

{- | A transaction whose body is encoded with an indefinite-length map: the
same fields, other bytes. Its identity is the hash of those bytes.
-}
data NonCanonical = NonCanonical
    { nonCanonicalBytes :: ByteString
    -- ^ the complete transaction
    , nonCanonicalHash :: ByteString
    -- ^ blake2b-256 of the body as these bytes carry it
    , nonCanonicalRef :: Int -> TxIn
    -- ^ the reference to its n-th output, under that hash
    }

nonCanonical :: ConwayTx -> NonCanonical
nonCanonical tx
    | BS.take 1 whole /= BS.pack [0x84] =
        error "Support.Resolution: a transaction is not a four-element array"
    | BS.take 1 body < BS.pack [0xa0] || BS.take 1 body >= BS.pack [0xb8] =
        error "Support.Resolution: the body is not a short definite map"
    | not (BS.isPrefixOf body (BS.drop 1 whole)) =
        error
            "Support.Resolution: the transaction does not carry its body bytes"
    | otherwise =
        NonCanonical
            { nonCanonicalBytes = bytes
            , nonCanonicalHash = digest
            , nonCanonicalRef = TxIn (TxId (safeOf digest)) . TxIx . fromIntegral
            }
  where
    whole = serialize' (eraProtVerHigh @ConwayEra) tx
    body = bodyBytesOf tx
    body' = BS.singleton 0xbf <> BS.drop 1 body <> BS.singleton 0xff
    rest = BS.drop (1 + BS.length body) whole
    bytes = BS.singleton 0x84 <> body' <> rest
    digest = hashToBytes (hashWith @Blake2b_256 id body')

-- * Entries and bundles

{- | A producer entry as the JSON holds it: the identity as hex text and
the envelope's three fields.
-}
data Entry = Entry
    { entryIdentity :: String
    , entryType :: String
    , entryCbor :: String
    }

-- | An honest entry: the transaction's own identity and encoding.
honestEntry :: ConwayTx -> Entry
honestEntry tx =
    Entry
        { entryIdentity = hexOf (identityOf tx)
        , entryType = "Tx ConwayEra"
        , entryCbor = T.unpack (envelopeCborHex' tx)
        }

envelopeCborHex' :: ConwayTx -> Text
envelopeCborHex' tx =
    TE.decodeUtf8 (B16.encode (serialize' (eraProtVerHigh @ConwayEra) tx))

-- | An entry recording an identity for the bytes given.
entryRecording :: ByteString -> ByteString -> Entry
entryRecording identity bytes =
    Entry
        { entryIdentity = hexOf identity
        , entryType = "Tx ConwayEra"
        , entryCbor = BC.unpack (B16.encode bytes)
        }

-- | The entry with the last byte of its recorded identity flipped.
wrongIdentity :: Entry -> Entry
wrongIdentity entry =
    entry
        { entryIdentity =
            hexOf
                ( flippedIdentity
                    ( either
                        (error "not hex")
                        id
                        (B16.decode (BC.pack (entryIdentity entry)))
                    )
                )
        }

entryJson :: Entry -> Value
entryJson entry =
    object
        [ "identity" .= entryIdentity entry
        , "envelope"
            .= object
                [ "type" .= entryType entry
                , "description" .= ("" :: String)
                , "cborHex" .= entryCbor entry
                ]
        ]

transactionJson :: ConwayTx -> Value
transactionJson tx =
    object
        [ "identity" .= hexOf (identityOf tx)
        , "envelope"
            .= object
                [ "type" .= ("Unwitnessed Tx ConwayEra" :: String)
                , "description" .= ("Ledger Cddl Format" :: String)
                , "cborHex" .= T.unpack (envelopeCborHex' tx)
                ]
        , "deadline" .= bodyDeadlineOf (tx ^. bodyTxL)
        , "effects" .= ([] :: [String])
        ]

-- | A version 2 bundle of the targets and the producers, as JSON.
bundleJson :: [ConwayTx] -> [Entry] -> Value
bundleJson txs entries =
    object
        [ "version" .= (2 :: Int)
        , "command" .= ("registry fold" :: String)
        , "networkMagic" .= magic
        , "stateToken" .= Null
        , "signers" .= [fixedSigner]
        , "transactions" .= map transactionJson txs
        , "producers" .= map entryJson entries
        ]

-- | The same transactions as a version 1 bundle.
bundleJsonV1 :: [ConwayTx] -> Value
bundleJsonV1 txs =
    object
        [ "version" .= (1 :: Int)
        , "command" .= ("registry fold" :: String)
        , "networkMagic" .= magic
        , "stateToken" .= Null
        , "signers" .= [fixedSigner]
        , "transactions" .= map transactionJson txs
        ]

-- | A directory holding a bundle, the vault of the fixed key and its key file.
newtype Stage = Stage {stageDir :: FilePath}

withBundle :: Value -> (Stage -> IO a) -> IO a
withBundle value action = withTempDir "v2" $ \dir -> do
    BSL.writeFile (dir </> "bundle.json") (encode value)
    writeVaultOf (dir </> "fixed.age") fixedKey
    BS.writeFile (dir </> "fixed.skey") (skeyEnvelope fixedKey)
    action (Stage dir)

-- | A JSON value written to a file.
writeValue :: FilePath -> Value -> IO ()
writeValue path = BSL.writeFile path . encode

-- | The environment that names a rule set.
rulesEnv :: Maybe FilePath -> [(String, String)]
rulesEnv = maybe [] (\path -> [("CWT_RULES", path)])

-- | @cwt bundle check@ on the stage's bundle.
checkStage :: Maybe FilePath -> Stage -> IO Run
checkStage rules (Stage dir) = do
    secret <- passphraseFile dir secretText
    cwtWith
        (rulesEnv rules)
        secret
        ["bundle", "check", dir </> "bundle.json"]

-- | The arguments that name the vault of the stage and its passphrase.
vaultArgs :: Stage -> [String]
vaultArgs (Stage dir) =
    ["--signing-key-vault", dir </> "fixed.age", "--passphrase-fd", "3"]

-- | @cwt sign@ on the stage bundle with the signer arguments given.
signStage :: Maybe FilePath -> [String] -> Stage -> IO Run
signStage rules signer (Stage dir) = do
    secret <- passphraseFile dir secretText
    cwtWith
        (rulesEnv rules)
        secret
        (["sign", dir </> "bundle.json"] <> signer)

-- | The witness files in the stage's directory.
signedWitnesses :: Stage -> IO [FilePath]
signedWitnesses (Stage dir) =
    filter (".witness" `isSuffixOf`) <$> listDirectory dir

-- * The scripts of the rule set

fixtureRules :: FilePath
fixtureRules = "test" </> "fixtures" </> "rules"

{- | The first 56-digit lowercase hex token of a file: the script hash the
shape pins.
-}
firstScriptHash :: FilePath -> IO String
firstScriptHash file = do
    content <- readFile file
    case [ token
         | token <- tokens content
         , length token == 56
         , all (`elem` ("0123456789abcdef" :: String)) token
         ] of
        token : _ -> pure token
        [] -> fail ("no script hash in " <> file)
  where
    tokens =
        words
            . map (\c -> if c `elem` ("\"(),:;#." :: String) then ' ' else c)

-- | The script hash the self-swap shape pins as the treasury.
treasuryHash :: IO String
treasuryHash =
    firstScriptHash (fixtureRules </> "shapes" </> "self-swap.shacl.ttl")

{- | The hash of the validator the Sundae blueprint calls @order.spend@,
read from the blueprint file itself.
-}
orderScript :: IO String
orderScript = do
    bytes <-
        BS.readFile
            (fixtureRules </> "blueprints" </> "sundae-order-typed.cip57.json")
    case eitherDecodeStrict bytes of
        Right (Object top)
            | Just (Array validators) <- KeyMap.lookup "validators" top
            , (hash : _) <-
                [ T.unpack hash
                | Object v <- toList validators
                , Just (String "order.spend") <- [KeyMap.lookup "title" v]
                , Just (String hash) <- [KeyMap.lookup "hash" v]
                ] ->
                pure hash
        other ->
            fail
                ( "no order.spend validator in the blueprint: " <> take 80 (show other)
                )

hexBytes :: String -> ByteString
hexBytes =
    either (error "Support.Resolution: not hex") id . B16.decode . BC.pack

-- | An output at the treasury script.
treasuryOutput :: String -> Integer -> TxOut ConwayEra
treasuryOutput hash = scriptOutputAt (hexBytes hash)

{- | A Sundae order, as the blueprint types it: the destination is a script
credential of the 28 bytes given, the owner and the strategy signers are
fixed, the pool is any.
-}
orderDatum :: ByteString -> Data ConwayEra
orderDatum destination =
    Data
        ( PLC.Constr
            0
            [ PLC.Constr 1 []
            , PLC.Constr 0 [PLC.B (BS.replicate 28 9)]
            , PLC.I 2_000_000
            , PLC.Constr
                0
                [ PLC.Constr
                    0
                    [ PLC.Constr 1 [PLC.B destination]
                    , PLC.Constr 1 []
                    ]
                , PLC.Constr 0 []
                ]
            , PLC.Constr 0 [PLC.Constr 0 [PLC.B (BS.replicate 28 8)]]
            , PLC.I 0
            ]
        )

-- | An output at the order script with the order inline.
orderOutput :: String -> Data ConwayEra -> TxOut ConwayEra
orderOutput script datum =
    scriptOutputAt (hexBytes script) 5_000_000
        & datumTxOutL .~ Datum (dataToBinaryData datum)

-- * Rule sets

{- | The rule set of the self-swap: the upstream shape, the Sundae order
blueprint registered at the order script, resolved inputs and typed
datums.
-}
selfSwapRules :: String -> RuleSpec
selfSwapRules script =
    noRules
        { specShapes = ["shapes/self-swap.shacl.ttl"]
        , specEvidence = ["resolved-inputs", "typed-datums"]
        , specBlueprints =
            [(script, "blueprints/sundae-order-typed.cip57.json")]
        }

{- | A shape of the tests' own, written into the shapes directory of a rule
set: it targets every node of the graph that has a transaction id, and each result of
its query is a violation carrying the message.
-}
writeProbe
    :: FilePath
    -- ^ the directory of the rule set
    -> String
    -- ^ the name of the shape, also its message
    -> String
    -- ^ the graph pattern, over @$this@, between the braces of the query
    -> IO ()
writeProbe dir name = writeProbeOn dir name "cardano:hasTxId"

{- | The same, selecting the nodes that have the predicate given (a name
with its prefix).
-}
writeProbeOn
    :: FilePath
    -> String
    -> String
    -> String
    -> IO ()
writeProbeOn dir name target query =
    writeFile
        (dir </> "shapes" </> name <> ".shacl.ttl")
        ( unlines
            [ "@prefix sh: <http://www.w3.org/ns/shacl#> ."
            , "@prefix w: <https://example.test/rules/probe#> ."
            , "@prefix cardano: <https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#> ."
            , "w:" <> name <> " a sh:NodeShape ;"
            , "  sh:targetSubjectsOf " <> target <> " ;"
            , "  sh:severity sh:Violation ;"
            , "  sh:sparql [ sh:message \"" <> probeMessage name <> "\" ;"
            , "    sh:select \"\"\"PREFIX cardano: <https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#>"
            , "    SELECT $this WHERE { " <> query <> " }\"\"\" ] ."
            ]
        )

-- | What a violation of the probe of that name says.
probeMessage :: String -> String
probeMessage name = "probe " <> name <> " fired"

{- | The join of the self-swap, without the index: the pattern is satisfied
when the transaction has an input whose producing transaction, as the
graph holds it, has any output at the script given.
-}
parentOutputAt :: String -> String -> String
parentOutputAt position script =
    "$this cardano:"
        <> position
        <> " ?in . ?in cardano:fromTxOutRef ?ref . ?ref cardano:hasTxId ?pid ."
        <> " ?ptx cardano:hasTxId ?pid ; cardano:hasOutput ?po ."
        <> " ?po cardano:atAddress ?a . ?a cardano:hasPaymentCredential ?pc ."
        <> " ?pc cardano:hasIdentifier ?id . ?id cardano:bytesHex \""
        <> script
        <> "\" ."

-- * The asset-flow oracle

{- | The asset-flow rows of a transaction as the graph library renders them
over the outputs given as resolved, and no operator data.
-}
resolvedAssetFlow
    :: [(TxIn, TxOut ConwayEra)] -> ConwayTx -> [String]
resolvedAssetFlow resolved tx =
    case rows of
        Right text -> lines (T.unpack (TE.decodeUtf8 text))
        Left why -> error ("Support.Resolution: no asset flow: " <> why)
  where
    rows = do
        txid <- first' (parseTxIdHex (T.pack (hexOf (identityOf tx))))
        emitted <- first' (emit tx (Map.fromList resolved) [] [])
        first'
            (renderView AssetFlow (Just txid) (serialize Turtle "tx" emitted))
    first' :: (Show e) => Either e a -> Either String a
    first' = either (Left . show) Right

-- | An output paid to a Byron address.
byronTxOut :: Integer -> TxOut ConwayEra
byronTxOut lovelace =
    mkBasicTxOut byronAddress (MaryValue (Coin lovelace) mempty)
