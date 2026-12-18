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
    , orderScriptHash

      -- * What the shape files say
    , unsupportedConstruct
    , messageFragments
    , shapeIri

      -- * Transactions
    , paying
    , payingTwice
    , payingOutputs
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
import Cardano.Tx.Shacl
    ( Reason (..)
    , Refusal (..)
    , defaultLimits
    , loadShapes
    )
import Cardano.Tx.View (ViewName (..), renderView)
import Cardano.Tx.View.AssetFlow (parseTxIdHex)
import Data.Aeson (Value, encode, object, (.=))
import Data.Aeson.Key (fromString)
import Data.Bits (complement, shiftR, xor, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.List (isInfixOf, isPrefixOf, stripPrefix)
import Data.Map.Strict qualified as Map
import Data.Sequence.Strict qualified as StrictSeq
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word32)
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
import System.Directory (copyFile, createDirectoryIfMissing)
import System.FilePath (takeFileName, (</>))

-- * Rule sets

-- | A rule set file and what it names, taken from the fixtures.
data RuleSpec = RuleSpec
    { specShapes :: [FilePath]
    -- ^ shape files, relative to @test/fixtures/rules@
    , specEvidence :: [String]
    , specOverlay :: Maybe FilePath
    -- ^ overlay file, relative to @test/fixtures/rules@
    , specBlueprints :: [(String, FilePath)]
    -- ^ script hash and blueprint, relative to @test/fixtures/rules@
    , specExtra :: [(String, Value)]
    -- ^ keys added to the manifest, for the refusals
    }

-- | A rule set with shapes to fill in and nothing else.
noRules :: RuleSpec
noRules = RuleSpec [] [] Nothing [] []

-- | The payment rule alone.
paymentRules :: RuleSpec
paymentRules = noRules{specShapes = ["shapes/payment-minimum.shacl.ttl"]}

fixtures :: FilePath
fixtures = "test" </> "fixtures" </> "rules"

{- | Write @rules.json@ under the directory, with the shapes, the overlay
and the blueprints it names beside it, by relative paths. Returns the
path of the rule set file.
-}
writeRuleSet :: FilePath -> RuleSpec -> IO FilePath
writeRuleSet dir spec = do
    createDirectoryIfMissing True (dir </> "shapes")
    mapM_
        ( \file ->
            copyFile (fixtures </> file) (dir </> "shapes" </> takeFileName file)
        )
        (specShapes spec)
    mapM_
        (\file -> copyFile (fixtures </> file) (dir </> takeFileName file))
        (maybe [] pure (specOverlay spec) <> map snd (specBlueprints spec))
    let manifest =
            object $
                [ "version" .= (1 :: Int)
                , "shapes" .= ("shapes" :: String)
                , "evidence" .= specEvidence spec
                ]
                    <> [ "overlay" .= takeFileName overlay
                       | Just overlay <- [specOverlay spec]
                       ]
                    <> [ "blueprints"
                        .= [ object
                            [ "script" .= script
                            , "file" .= takeFileName file
                            ]
                           | (script, file) <- specBlueprints spec
                           ]
                       | not (null (specBlueprints spec))
                       ]
                    <> [fromString key .= value | (key, value) <- specExtra spec]
        path = dir </> "rules.json"
    BS.writeFile path (BSL.toStrict (encode manifest))
    pure path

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

-- | A Byron address.
byronAddress :: Addr
byronAddress =
    case decodeAddrEither bytes of
        Right address@AddrBootstrap{} -> address
        other -> error ("Support.Rules: not a Byron address: " <> show other)
  where
    inner =
        BS.concat
            [ BS.pack [0x83, 0x58, 0x1c]
            , BS.replicate 28 0x0b
            , BS.pack [0xa0, 0x00]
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
