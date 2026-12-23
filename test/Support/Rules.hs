{- |
Module      : Support.Rules
Description : Producers and oracles for the rule-checked signing specs
License     : Apache-2.0

Builds what the rule specs need from producers: transactions with the
ledger, rule sets from the committed fixtures, and the expected
asset-flow rows from the graph library's own renderer over the ledger's
decoding. None of it calls the code under test.
-}
module Support.Rules
    ( -- * Rule sets
      RuleSpec (..)
    , noRules
    , paymentRules
    , writeRuleSet
    , addRuleFile
    , manifestFile
    , orderScriptHash

      -- * The fixtures rule sets are made of
    , paymentMinimumRule
    , noticesRule
    , frozenDestinationRule
    , selfSwapRule
    , inertRule
    , nestedConstraintRule
    , operatorOverlay
    , orderBlueprint
    , orderListBlueprint
    , bareBlueprint
    , sundaeBlueprint
    , fixtures

      -- * What the loader says of a package
    , loaded
    , packageFacts
    , noRulesPass
    , packagePass
    , packagePassOf
    , packagePassPinnedOf

      -- * What the shape files say
    , unsupportedConstruct
    , messageFragments
    , shapeIri

      -- * Transactions
    , paying
    , payingTwice
    , payingOutputs
    , withOutputs
    , outputTo
    , atScript
    , atKeyThenScript
    , atScriptThenKey
    , collateralReturnAt
    , datumHashHex
    , listOrder
    , noDatum
    , inlineDatum
    , hashedDatum
    , goodOrder
    , badOrder
    , withDatumWitness
    , byronOutput
    , byronAddress
    , byronMainnetAddress

      -- * The asset-flow oracle
    , assetFlowRows
    ) where

import Cardano.Crypto.Hash.Class (hashToBytes)
import Cardano.Ledger.Address (Addr (..), decodeAddrEither)
import Cardano.Ledger.Api.Scripts.Data
    ( Data (..)
    , Datum (..)
    , dataToBinaryData
    , hashData
    )
import Cardano.Ledger.Api.Tx (witsTxL)
import Cardano.Ledger.Api.Tx.Body
    ( collateralReturnTxBodyL
    , outputsTxBodyL
    )
import Cardano.Ledger.Api.Tx.Out (TxOut, datumTxOutL, mkBasicTxOut)
import Cardano.Ledger.Api.Tx.Wits (TxDats (..), datsTxWitsL)
import Cardano.Ledger.BaseTypes (StrictMaybe (..))
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Hashes (extractHash)
import Cardano.Ledger.Mary.Value (MaryValue (..))
import Cardano.Tx.Graph.Emit (EmitFormat (..), emit, serialize)
import Cardano.Tx.RuleSet
    ( RuleSetPackage (..)
    , loadRuleSetPackage
    , renderPackageIdentity
    , renderPackageRefusal
    )
import Cardano.Tx.Shacl
    ( Reason (..)
    , Refusal (..)
    , defaultLimits
    , loadShapes
    )
import Cardano.Tx.View (ViewName (..), renderView)
import Cardano.Tx.View.AssetFlow (parseTxIdHex)
import Control.Monad (forM_)
import Data.Aeson (Value (..), decode, encode, object, (.=))
import Data.Aeson.Key (fromString)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bits (complement, shiftR, xor, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.Foldable (toList)
import Data.Functor ((<&>))
import Data.List (isInfixOf, isPrefixOf, stripPrefix)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Sequence.Strict qualified as StrictSeq
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word32, Word8)
import Lens.Micro ((&), (.~))
import PlutusCore.Data qualified as PLC
import Support.Ledger
    ( ConwayTx
    , addressOf
    , fixedKey
    , funding
    , hexOf
    , identityOf
    , scriptOutput
    , spendingBody
    , txOf
    )
import Support.Wallet (Run (..))
import System.Directory
    ( copyFile
    , createDirectoryIfMissing
    , doesFileExist
    )
import System.Exit (ExitCode (..))
import System.FilePath
    ( takeBaseName
    , takeDirectory
    , takeFileName
    , (<.>)
    , (</>)
    )
import Test.Hspec
    ( Expectation
    , expectationFailure
    , shouldBe
    , shouldSatisfy
    )

-- * Rule sets

{- | A rule set package and what it names, taken from the fixtures. Every
file is named relative to @test/fixtures/rules@ and written under the
package by its own name.
-}
data RuleSpec = RuleSpec
    { specShapes :: [FilePath]
    -- ^ rule files; none means the one rule that never fires
    , specEvidence :: [String]
    , specOverlay :: Maybe FilePath
    -- ^ overlay file
    , specBlueprints :: [(String, FilePath)]
    -- ^ script hash and blueprint file
    , specExtra :: [(String, Value)]
    -- ^ keys added to the manifest, for the refusals
    }

-- | A rule set with the rule that never fires and nothing else.
noRules :: RuleSpec
noRules = RuleSpec [] [] Nothing [] []

-- | The payment rule alone.
paymentRules :: RuleSpec
paymentRules = noRules{specShapes = [paymentMinimumRule]}

-- | The fixtures the rule sets are made of.
paymentMinimumRule
    , noticesRule
    , frozenDestinationRule
    , selfSwapRule
    , inertRule
    , nestedConstraintRule
    , operatorOverlay
    , orderBlueprint
    , orderListBlueprint
    , bareBlueprint
    , sundaeBlueprint
        :: FilePath
paymentMinimumRule = "packages/payment-minimum/rules/payment-minimum.shacl.ttl"
noticesRule = "packages/notices/rules/notices.shacl.ttl"
frozenDestinationRule = "packages/frozen-destination/rules/frozen-destination.shacl.ttl"
selfSwapRule = "packages/self-swap/rules/self-swap.shacl.ttl"
inertRule = "packages/inert/rules/inert.shacl.ttl"
nestedConstraintRule = "unsupported/nested-constraint.shacl.ttl"
operatorOverlay = "packages/frozen-destination/overlay/operator.ttl"
orderBlueprint = "packages/blueprints/blueprints/order.cip57.json"
orderListBlueprint = "packages/blueprints/blueprints/order-list.cip57.json"
bareBlueprint = "packages/blueprints/blueprints/bare.cip57.json"
sundaeBlueprint = "packages/self-swap/blueprints/sundae-order-typed.cip57.json"

-- | The directory of the fixtures.
fixtures :: FilePath
fixtures = "test" </> "fixtures" </> "rules"

-- | The ontology the fixtures are bound to.
vocabulary :: Value
vocabulary =
    object ["iri" .= vocabularyIri, "version" .= vocabularyVersion]

-- | The IRI and the version of the ontology the fixtures are bound to.
vocabularyIri, vocabularyVersion :: String
vocabularyIri =
    "https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano/transactions"
vocabularyVersion = "0.1.0-phaseA"

{- | Write a rule set package at the directory: the manifest, the rule
files with their examples, the overlay and the blueprints it names, each
under its own name. Returns the directory, which is what @--rules@ names.

A rule file of a fixture package brings the examples its package gives
it. A rule of the tests' own has the placeholder examples every package
needs: the loader reads them and never runs them.
-}
writeRuleSet :: FilePath -> RuleSpec -> IO FilePath
writeRuleSet dir spec = do
    createDirectoryIfMissing True dir
    entries <- mapM (copyRule dir) rules
    forM_ (maybe [] pure (specOverlay spec)) $ \file ->
        copyInto (fixtures </> file) (dir </> "overlay" </> takeFileName file)
    forM_ (map snd (specBlueprints spec)) $ \file ->
        copyInto
            (fixtures </> file)
            (dir </> "blueprints" </> takeFileName file)
    let manifest =
            object $
                [ "format" .= (1 :: Int)
                , "name" .= ("rules-under-test" :: String)
                , "version" .= ("1.0.0" :: String)
                , "vocabulary" .= vocabulary
                , "evidence" .= specEvidence spec
                , "rules" .= entries
                ]
                    <> [ "overlay" .= ("overlay/" <> takeFileName overlay)
                       | Just overlay <- [specOverlay spec]
                       ]
                    <> [ "blueprints"
                        .= [ object
                            [ "script" .= script
                            , "file" .= ("blueprints/" <> takeFileName file)
                            ]
                           | (script, file) <- specBlueprints spec
                           ]
                       | not (null (specBlueprints spec))
                       ]
                    <> [fromString key .= value | (key, value) <- specExtra spec]
    writeManifest dir manifest
    pure dir
  where
    rules = if null (specShapes spec) then [inertRule] else specShapes spec

-- | The manifest of a package.
manifestFile :: FilePath -> FilePath
manifestFile dir = dir </> "rule-set.json"

writeManifest :: FilePath -> Value -> IO ()
writeManifest dir = BS.writeFile (manifestFile dir) . BSL.toStrict . encode

copyInto :: FilePath -> FilePath -> IO ()
copyInto from to =
    createDirectoryIfMissing True (takeDirectory to) >> copyFile from to

{- | Copy a rule file of a fixture into the package, with its examples
when its fixture package has them, and say how the manifest lists it.
-}
copyRule :: FilePath -> FilePath -> IO Value
copyRule dir file = do
    let name = takeFileName file
        rule = "rules" </> name
        source = takeDirectory (takeDirectory (fixtures </> file))
    copyInto (fixtures </> file) (dir </> rule)
    found <- doesFileExist (manifestFile source)
    listed <-
        if found
            then
                (decode . BSL.fromStrict <$> BS.readFile (manifestFile source))
                    <&> \case
                        Just (Object top)
                            | Just (Array entries) <- KeyMap.lookup "rules" top ->
                                listToMaybe
                                    [ examples
                                    | Object entry <- toList entries
                                    , Just (String path) <- [KeyMap.lookup "file" entry]
                                    , T.unpack path == rule
                                    , Just examples <- [KeyMap.lookup "examples" entry]
                                    ]
                        _ -> Nothing
            else pure Nothing
    examples <- case listed of
        Just found' -> relocate source dir (takeBaseName (takeBaseName name)) found'
        Nothing -> placeholderExamples dir
    pure (object ["file" .= rule, "examples" .= examples])

{- | The examples a fixture package gives a rule, with their files copied
under @examples/<rule>@ of the new package.
-}
relocate :: FilePath -> FilePath -> String -> Value -> IO Value
relocate source dir rule = \case
    Object kinds -> Object <$> traverse kind kinds
    other -> pure other
  where
    kind = \case
        Array items -> Array <$> traverse item items
        other -> pure other
    item = \case
        Object fields -> Object <$> traverse field fields
        other -> pure other
    field = \case
        String path -> String <$> move path
        Array paths ->
            Array
                <$> traverse (\case String p -> String <$> move p; o -> pure o) paths
        other -> pure other
    move path = do
        let target = "examples" </> rule </> takeFileName (T.unpack path)
        copyInto (source </> T.unpack path) (dir </> target)
        pure (T.pack target)

{- | The two example transactions every rule of the tests' own is listed
with.
-}
placeholderExamples :: FilePath -> IO Value
placeholderExamples dir = do
    forM_ ["violating", "satisfying"] $ \kind ->
        copyInto
            ( fixtures
                </> "packages"
                </> "payment-minimum"
                </> "examples"
                </> kind <.> "hex"
            )
            (dir </> "examples" </> "placeholder" </> kind <.> "hex")
    pure $
        object
            [ "violating"
                .= [ object
                        ["transaction" .= ("examples/placeholder/violating.hex" :: String)]
                   ]
            , "satisfying"
                .= [ object
                        ["transaction" .= ("examples/placeholder/satisfying.hex" :: String)]
                   ]
            ]

{- | Add a rule of the tests' own to a package written by 'writeRuleSet':
the file under @rules@ and its line in the manifest; a rule file the
manifest already lists is written over.
-}
addRuleFile :: FilePath -> String -> String -> IO ()
addRuleFile dir name content = do
    let rule = "rules" </> name <.> "shacl.ttl"
    createDirectoryIfMissing True (dir </> "rules")
    writeFile (dir </> rule) content
    examples <- placeholderExamples dir
    bytes <- BS.readFile (manifestFile dir)
    case decode (BSL.fromStrict bytes) of
        Just (Object top)
            | Just (Array listed) <- KeyMap.lookup "rules" top
            , any (listsRule rule) listed ->
                pure ()
            | Just (Array listed) <- KeyMap.lookup "rules" top ->
                writeManifest dir . Object $
                    KeyMap.insert
                        "rules"
                        ( Array
                            ( listed
                                <> pure (object ["file" .= rule, "examples" .= examples])
                            )
                        )
                        top
        _ -> fail ("Support.Rules: no manifest at " <> dir)

-- | Whether a manifest entry lists the rule file.
listsRule :: FilePath -> Value -> Bool
listsRule rule = \case
    Object entry -> KeyMap.lookup "file" entry == Just (String (T.pack rule))
    _ -> False

-- | The hash of the script 'atScript' pays, as the fixtures name it.
orderScriptHash :: String
orderScriptHash = hexOf (BS.replicate 28 7)

-- * What the shape files say

{- | The construct the rule library names when it refuses the shape
file.
-}
unsupportedConstruct :: FilePath -> IO String
unsupportedConstruct file = do
    bytes <- BS.readFile (fixtures </> file)
    case loadShapes defaultLimits [(file, bytes)] of
        Left Refusal{refusalReason = Unsupported name} -> pure (T.unpack name)
        Left other -> fail ("refused otherwise: " <> show other)
        Right _ -> fail (file <> " is not refused")

{- | The literal pieces of the message of the shape file, between its
placeholders: what a violation of the rule must carry.
-}
messageFragments :: FilePath -> IO [String]
messageFragments file = do
    content <- lines <$> readFile (fixtures </> file)
    case [ quoted
         | l <- content
         , Just rest <- [stripPrefix "sh:message \"" (dropWhile (== ' ') l)]
         , let quoted = takeWhile (/= '"') rest
         ] of
        quoted : _ -> pure (filter (not . null) (pieces quoted))
        [] -> fail ("no message in " <> file)
  where
    pieces text = case break (== '{') text of
        (before, _ : rest) -> before : pieces (drop 1 (dropWhile (/= '}') rest))
        (before, []) -> [before]

{- | The IRI of the first shape of the file, expanded with the file's own
prefix declaration.
-}
shapeIri :: FilePath -> IO String
shapeIri file = do
    content <- lines <$> readFile (fixtures </> file)
    let prefixes =
            [ (name, takeWhile (/= '>') (drop 1 (dropWhile (/= '<') iri)))
            | ["@prefix", name, iri, "."] <- map words content
            ]
    case [ l
         | l <- content
         , not ("@" `isPrefixOf` l)
         , not ("#" `isPrefixOf` l)
         , not (" " `isPrefixOf` l)
         , ":" `isInfixOf` l
         ] of
        subject : _ ->
            let (prefix, local) = break (== ':') subject
            in  case lookup (prefix <> ":") prefixes of
                    Just base -> pure (base <> drop 1 local)
                    Nothing -> fail ("unknown prefix in " <> file)
        [] -> fail ("no shape in " <> file)

-- * Transactions

bound :: (Num a) => a
bound = 5000

outputTo :: Addr -> Integer -> TxOut ConwayEra
outputTo address lovelace =
    mkBasicTxOut address (MaryValue (Coin lovelace) mempty)

withOutputs :: Int -> [TxOut ConwayEra] -> ConwayTx
withOutputs n outputs =
    txOf
        ( spendingBody fixedKey [funding n] bound
            & outputsTxBodyL .~ StrictSeq.fromList outputs
        )

{- | A transaction spending the n-th funding reference and paying the
fixed key the lovelace given.
-}
paying :: Int -> Integer -> ConwayTx
paying n lovelace = payingOutputs n [lovelace]

-- | The same, paying two outputs.
payingTwice :: Int -> Integer -> Integer -> ConwayTx
payingTwice n one two = payingOutputs n [one, two]

-- | The same, paying one output per amount given.
payingOutputs :: Int -> [Integer] -> ConwayTx
payingOutputs n =
    withOutputs n . map (outputTo (addressOf fixedKey))

{- | A transaction paying an output locked by the script of
'orderScriptHash', with the datum given.
-}
atScript :: Int -> Datum ConwayEra -> ConwayTx
atScript n datum =
    withOutputs n [scriptOutput 7 & datumTxOutL .~ datum]

{- | A transaction paying the fixed key and the order script, both
outputs with the datum given, in that order and in the other one.
-}
atKeyThenScript, atScriptThenKey :: Int -> Datum ConwayEra -> ConwayTx
atKeyThenScript n = withOutputs n . keyAndScript
atScriptThenKey n = withOutputs n . reverse . keyAndScript

keyAndScript :: Datum ConwayEra -> [TxOut ConwayEra]
keyAndScript datum =
    [ outputTo (addressOf fixedKey) 20_000_000 & datumTxOutL .~ datum
    , scriptOutput 7 & datumTxOutL .~ datum
    ]

{- | A transaction whose only output goes to the fixed key, with no
datum, and whose collateral return is locked by the order script, with
the datum given.
-}
collateralReturnAt :: Int -> Datum ConwayEra -> ConwayTx
collateralReturnAt n datum =
    txOf
        ( spendingBody fixedKey [funding n] bound
            & outputsTxBodyL
                .~ StrictSeq.fromList [outputTo (addressOf fixedKey) 20_000_000]
            & collateralReturnTxBodyL
                .~ SJust (scriptOutput 7 & datumTxOutL .~ datum)
        )

-- | The hash of a datum, in lowercase hex, as the ledger computes it.
datumHashHex :: Data ConwayEra -> String
datumHashHex = hexOf . hashToBytes . extractHash . hashData

-- | An order of the list blueprint: an amount and a list.
listOrder :: Data ConwayEra
listOrder = Data (PLC.Constr 0 [PLC.I 42, PLC.List [PLC.I 1]])

noDatum :: Datum ConwayEra
noDatum = NoDatum

inlineDatum :: Data ConwayEra -> Datum ConwayEra
inlineDatum = Datum . dataToBinaryData

hashedDatum :: Data ConwayEra -> Datum ConwayEra
hashedDatum = DatumHash . hashData

-- | An order the fixture blueprint decodes, and one it does not.
goodOrder, badOrder :: Data ConwayEra
goodOrder = Data (PLC.Constr 0 [PLC.I 42])
badOrder = Data (PLC.I 1)

-- | The transaction carrying the datum among its witnesses.
withDatumWitness :: Data ConwayEra -> ConwayTx -> ConwayTx
withDatumWitness datum tx =
    tx
        & witsTxL . datsTxWitsL
            .~ TxDats (Map.singleton (hashData datum) datum)

{- | A transaction paying a Byron address, built from the address layout:
the root, empty attributes and the type, wrapped in tag 24 with its
CRC32.
-}
byronOutput :: Int -> ConwayTx
byronOutput n = withOutputs n [outputTo byronAddress 2_000_000]

{- | A Byron address of the test network of magic 42, the network the
bundles of the specs are built for: its attributes carry the protocol
magic.
-}
byronAddress :: Addr
byronAddress = byronAddressWith [0xa1, 0x02, 0x42, 0x18, 0x2a]

-- | A Byron address of mainnet: its attributes are empty.
byronMainnetAddress :: Addr
byronMainnetAddress = byronAddressWith [0xa0]

-- | A Byron address with the attributes given, as their CBOR map.
byronAddressWith :: [Word8] -> Addr
byronAddressWith attributes =
    case decodeAddrEither bytes of
        Right address@AddrBootstrap{} -> address
        other -> error ("Support.Rules: not a Byron address: " <> show other)
  where
    inner =
        BS.concat
            [ BS.pack [0x83, 0x58, 0x1c]
            , BS.replicate 28 0x0b
            , BS.pack (attributes <> [0x00])
            ]
    crc = crc32 inner
    bytes =
        BS.concat
            [ BS.pack [0x82, 0xd8, 0x18, 0x58, fromIntegral (BS.length inner)]
            , inner
            , BS.pack
                ( 0x1a
                    : [ fromIntegral (crc `shiftR` shift .&. 0xff)
                      | shift <- [24, 16, 8, 0]
                      ]
                )
            ]

crc32 :: ByteString -> Word32
crc32 = complement . BS.foldl' step 0xffffffff
  where
    step c byte = iterate reduce (c `xor` fromIntegral byte) !! 8
    reduce c
        | c .&. 1 == 1 = (c `shiftR` 1) `xor` 0xedb88320
        | otherwise = c `shiftR` 1

-- * The asset-flow oracle

{- | The asset-flow rows of a transaction, as the graph library renders
them over an empty resolved map and no operator data.
-}
assetFlowRows :: ConwayTx -> [String]
assetFlowRows tx =
    case rows of
        Right text -> lines (T.unpack (TE.decodeUtf8 text))
        Left why -> error ("Support.Rules: no asset flow: " <> why)
  where
    rows = do
        txid <-
            first' (parseTxIdHex (T.pack (hexOf (identityOf tx))))
        emitted <- first' (emit tx Map.empty [] [])
        first'
            (renderView AssetFlow (Just txid) (serialize Turtle "tx" emitted))
    first' :: (Show e) => Either e a -> Either String a
    first' = either (Left . show) Right

-- * What the loader says of a package

{- | The package at the directory, as the loader of the library reads it:
what the program under test must agree with.
-}
loaded :: FilePath -> IO RuleSetPackage
loaded dir =
    loadRuleSetPackage Nothing dir >>= \case
        Left refusal -> fail (T.unpack (renderPackageRefusal refusal))
        Right package -> pure package

{- | The name, the version, the identity, the vocabulary IRI and its
version of the package at the directory, as text.
-}
packageFacts :: FilePath -> IO [String]
packageFacts dir = do
    package <- loaded dir
    let (iri, version) = packageVocabulary package
    pure
        ( map
            T.unpack
            [ packageName package
            , packageVersion package
            , renderPackageIdentity (packageId package)
            , iri
            , version
            ]
        )

{- | A run that succeeded and said nothing but that no rules were
applied and no context is in use: those two lines, and nothing else, on
standard error.
-}
noRulesPass :: Run -> Expectation
noRulesPass run = do
    runExit run `shouldBe` ExitSuccess
    runErr run `shouldBe` "no rules applied\ncontext: none in use\n"

{- | A passing run of a command given a rule set package that no pin
named: standard error holds one line, the package line, with the loader's
own facts about the package at the directory.
-}
packagePassOf :: FilePath -> Run -> Expectation
packagePassOf = packagePassWith ", identity not pinned"

-- | The same for a package whose identity was pinned.
packagePassPinnedOf :: FilePath -> Run -> Expectation
packagePassPinnedOf = packagePassWith ", identity matched"

packagePassWith :: String -> FilePath -> Run -> Expectation
packagePassWith pin dir run = do
    runExit run `shouldBe` ExitSuccess
    facts <- packageFacts dir
    lines (runErr run)
        `shouldBe` [expectedPackageLine pin facts, "context: none in use"]

{- | The same, where the directory is not at hand: one package line of
the form the commands print, for a package this module wrote and no pin
named, whose identity is 64 lowercase hex digits.
-}
packagePass :: Run -> Expectation
packagePass run = do
    runExit run `shouldBe` ExitSuccess
    case lines (runErr run) of
        [line, "context: none in use"] -> do
            let prefix = "rule set: rules-under-test 1.0.0 sha256:"
                (digits, rest) = splitAt 64 (drop (length prefix) line)
            take (length prefix) line `shouldBe` prefix
            digits `shouldSatisfy` all (`elem` ("0123456789abcdef" :: String))
            length digits `shouldBe` 64
            rest
                `shouldBe` ( ", identity not pinned, vocabulary "
                                <> vocabularyIri
                                <> " "
                                <> vocabularyVersion
                           )
        other -> expectationFailure ("not one package line: " <> show other)

-- | The package line of a package, from the loader's facts.
expectedPackageLine :: String -> [String] -> String
expectedPackageLine pin facts =
    "rule set: "
        <> unwords (take 3 facts)
        <> pin
        <> ", vocabulary "
        <> unwords (drop 3 facts)
