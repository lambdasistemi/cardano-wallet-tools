{- |
Module      : Cardano.Wallet.Tools.Ledger.SignViewDatumSpec
Description : The signer's view shows each output's datum
License     : Apache-2.0

Every output the view lists, and the collateral return, is followed by
what its datum is: the contents of an inline datum, the hash of a datum
given by hash with the datum of the witnesses when it carries it, and
nothing for an output with no datum. A datum at a script the rule set
package has a blueprint for is shown by the names the blueprint gives
the fields.

Every transaction is built with the ledger, every datum hash is the
hash the ledger computes, every raw text is derived from the plutus data
by an oracle written in "Support.SignView", and the field names of a
typed datum are read from the blueprint file the package carries. The
view is read as a function of the bundle and the package, and again as
the process @cwt sign@ writes it.
-}
module Cardano.Wallet.Tools.Ledger.SignViewDatumSpec (spec) where

import Cardano.Ledger.Api.Scripts.Data (Data (..), hashData)
import Cardano.Ledger.Api.Tx (witsTxL)
import Cardano.Ledger.Api.Tx.Out (datumTxOutL)
import Cardano.Ledger.Api.Tx.Wits (TxDats (..), datsTxWitsL)
import Cardano.Ledger.Conway (ConwayEra)
import Control.Monad (forM_)
import Data.Aeson (Value (..), eitherDecodeFileStrict)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.Foldable (toList)
import Data.List (intercalate, isInfixOf, isPrefixOf, sortOn)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Lens.Micro ((&), (.~))
import PlutusCore.Data qualified as PLC
import Support.BeforeSigning (asBefore)
import Support.Ledger
import Support.Resolution (bundleJsonV1, writeValue)
import Support.Rules
    ( RuleSpec (..)
    , atScript
    , bareBlueprint
    , collateralReturnAt
    , datumHashHex
    , fixtures
    , goodOrder
    , hashedDatum
    , inlineDatum
    , loaded
    , noDatum
    , noRules
    , orderBlueprint
    , orderScriptHash
    , withDatumWitness
    , withOutputs
    , writeRuleSet
    )
import Support.SignView
import Support.Vault (withTempDir)
import Support.Wallet (Run (..))
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec = describe "the signer's view shows the datum of each output" $ do
    inlineRaw
    inlineTyped
    mismatchedFlow
    byHash
    absent
    terminalSafe
    processView

-- * What the specs read

-- | The package whose blueprint types the datums at the order script.
orderRules :: RuleSpec
orderRules = noRules{specBlueprints = [(orderScriptHash, orderBlueprint)]}

-- | The package whose blueprint types the booking datums at the order script.
bookingRules :: RuleSpec
bookingRules =
    noRules{specBlueprints = [(orderScriptHash, bookingBlueprint)]}

-- | A package whose blueprint names fields with hostile text.
hostileRules :: RuleSpec
hostileRules =
    noRules{specBlueprints = [(orderScriptHash, hostileBlueprint)]}

bookingBlueprint, hostileBlueprint :: FilePath
bookingBlueprint = "packages/blueprints/blueprints/booking.cip57.json"
hostileBlueprint = "packages/blueprints/blueprints/hostile.cip57.json"

{- | The lines of the one transaction of a view of it, under the package
written from the rule set or under none.
-}
blockUnder :: Maybe RuleSpec -> ConwayTx -> IO [String]
blockUnder rules tx = case rules of
    Nothing -> pure (firstBlock (plainView tx))
    Just wanted -> withTempDir "datum-rules" $ \dir -> do
        package <- writeRuleSet dir wanted >>= loaded
        pure (firstBlock (bundleView (Just package) (v1Bundle [tx])))
  where
    firstBlock ls = case blocksOf ls of
        b : _ -> b
        [] -> error "no transaction in the view"

{- | What the view says under the output of an index: the lines indented
below its row, and nothing of the row itself.
-}
underOutput :: Int -> [String] -> [String]
underOutput n = drop 1 . sectionOf ("output " <> show n)

-- | What the view says under the collateral return.
underCollateralReturn :: [String] -> [String]
underCollateralReturn = drop 1 . sectionOf "collateral return"

-- | The datum line of a raw datum.
rawLine :: PLC.Data -> String
rawLine datum = "    datum: " <> renderData datum

-- | The line that says a datum does not match the blueprint of its script.
mismatchLine :: String
mismatchLine = "    datum does not match the blueprint of its script"

-- | The line of a datum given by hash.
hashLine :: String -> String
hashLine hash = "    datum hash: " <> hash

-- | The line of a datum the witnesses carry, whatever the text after it.
witnessLine :: String -> String
witnessLine rest = "    datum (from the witnesses): " <> rest

-- | The datum of the order blueprint, in the typed spelling.
orderTyped :: Integer -> String
orderTyped amount = "Constr 0 {amount: " <> show amount <> "}"

-- * The booking

{- | The titles of the fields of a definition of a blueprint file, in the
order the blueprint declares them: read from the file the package carries.
-}
fieldTitles :: FilePath -> String -> IO [String]
fieldTitles file definition = do
    parsed <- eitherDecodeFileStrict (fixtures </> file)
    case parsed of
        Right (Object top)
            | Just (Object defs) <- KeyMap.lookup "definitions" top
            , Just (Object def) <- KeyMap.lookup (Key.fromString definition) defs
            , Just (Array fields) <- KeyMap.lookup "fields" def ->
                pure
                    [ T.unpack title
                    | Object field <- toList fields
                    , Just (String title) <- [KeyMap.lookup "title" field]
                    ]
        other ->
            fail
                ( "not a blueprint with " <> definition <> ": " <> take 80 (show other)
                )

-- | The datum of a booking, every field of it different from another booking's.
booking :: Integer -> PLC.Data
booking seed =
    PLC.Constr
        0
        [ PLC.B (BS.replicate 28 (fromIntegral seed))
        , PLC.I (1_700_000_000 + seed)
        , PLC.I (5_000_000 + seed)
        , PLC.I (200_000 + seed)
        , PLC.List [PLC.I seed, PLC.I (negate seed)]
        , PLC.Map
            [ (PLC.I (seed + 100), PLC.B (BS.pack [0xca, 0xfe, fromIntegral seed]))
            ]
        , PLC.Constr 0 [PLC.B (BS.replicate 32 (fromIntegral seed + 1))]
        ]

{- | The typed spelling of the booking of a seed, derived from the datum's
values and the titles of the blueprint: the fields in the order of their
names, the nested constructor, the list and the map each as the library
gives them.
-}
bookingTyped :: [String] -> Integer -> String
bookingTyped titles seed =
    "Constr 0 {"
        <> intercalate
            ", "
            [name <> ": " <> value | (name, value) <- sortedByName]
        <> "}"
  where
    sortedByName = sortOn fst (zip titles values)
    values =
        [ "0x" <> hexOf (BS.replicate 28 (fromIntegral seed))
        , show (1_700_000_000 + seed)
        , show (5_000_000 + seed)
        , show (200_000 + seed)
        , "[" <> intercalate ", " [show seed, show (negate seed)] <> "]"
        , "[{key: "
            <> show (seed + 100)
            <> ", value: 0x"
            <> hexOf (BS.pack [0xca, 0xfe, fromIntegral seed])
            <> "}]"
        , "{key: 0x" <> hexOf (BS.replicate 32 (fromIntegral seed + 1)) <> "}"
        ]

-- * inline-datum-raw

inlineRaw :: Spec
inlineRaw = describe
    "an inline datum with no blueprint is shown as raw plutus data"
    $ do
        let first =
                PLC.Constr
                    0
                    [PLC.I 7, PLC.B (BS.pack [0xde, 0xad, 0xbe, 0xef])]
            second =
                PLC.Constr
                    9
                    [ PLC.List [PLC.I (-5), PLC.I 123_456_789_012_345_678_901_234_567_890]
                    , PLC.Map [(PLC.I 1, PLC.B BS.empty)]
                    ]
        it
            "shows each datum under its own output, at a script the package has no blueprint for"
            $ do
                block <-
                    blockUnder
                        (Just orderRules)
                        ( withOutputs
                            1
                            [ scriptOutput 9 & datumTxOutL .~ inlineDatum (dataOf first)
                            , scriptOutput 9 & datumTxOutL .~ inlineDatum (dataOf second)
                            ]
                        )
                underOutput 0 block `shouldBe` [rawLine first]
                underOutput 1 block `shouldBe` [rawLine second]
        it "shows it at a key address too" $ do
            block <-
                blockUnder
                    (Just orderRules)
                    ( withOutputs
                        2
                        [ keyOutputOf fixedKey 20_000_000
                            & datumTxOutL .~ inlineDatum (dataOf first)
                        , keyOutputOf strangerKey 30_000_000
                            & datumTxOutL .~ inlineDatum (dataOf second)
                        ]
                    )
            underOutput 0 block `shouldBe` [rawLine first]
            underOutput 1 block `shouldBe` [rawLine second]
        it
            "shows it when there is no package at all, even at the script a blueprint would type"
            $ do
                block <-
                    blockUnder
                        Nothing
                        (atScript 3 (inlineDatum goodOrder))
                underOutput 0 block `shouldBe` [rawLine (plutus goodOrder)]
        it "shows it at the collateral return" $ do
            block <-
                blockUnder
                    Nothing
                    (collateralReturnAt 4 (inlineDatum goodOrder))
            underCollateralReturn block `shouldBe` [rawLine (plutus goodOrder)]
        it
            "shows it at a script the package's blueprint is not registered for, though another blueprint is"
            $ do
                block <-
                    blockUnder
                        (Just noRules{specBlueprints = [(orderScriptHash, bareBlueprint)]})
                        ( withOutputs
                            5
                            [scriptOutput 9 & datumTxOutL .~ inlineDatum (dataOf first)]
                        )
                underOutput 0 block `shouldBe` [rawLine first]

-- * inline-datum-typed

inlineTyped :: Spec
inlineTyped = describe
    "an inline datum at a script the package types is shown by the blueprint's field names"
    $ do
        it
            "names the fields of the order and keeps the constructor of the datum"
            $ do
                block <-
                    blockUnder (Just orderRules) (atScript 10 (inlineDatum goodOrder))
                underOutput 0 block `shouldBe` ["    datum: " <> orderTyped 42]
        it
            "types each of two bookings by the titles of the blueprint, every kind of field"
            $ do
                titles <- fieldTitles bookingBlueprint "Booking"
                length titles `shouldBe` 7
                block <-
                    blockUnder
                        (Just bookingRules)
                        ( withOutputs
                            11
                            [ scriptOutput 7 & datumTxOutL .~ inlineDatum (dataOf (booking 1))
                            , scriptOutput 7 & datumTxOutL .~ inlineDatum (dataOf (booking 2))
                            ]
                        )
                underOutput 0 block
                    `shouldBe` ["    datum: " <> bookingTyped titles 1]
                underOutput 1 block
                    `shouldBe` ["    datum: " <> bookingTyped titles 2]
        it "types the datum of the collateral return" $ do
            block <-
                blockUnder
                    (Just orderRules)
                    (collateralReturnAt 12 (inlineDatum goodOrder))
            underCollateralReturn block
                `shouldBe` ["    datum: " <> orderTyped 42]
        forM_
            [ ("an integer where the blueprint has a constructor", PLC.I 1)
            , ("a constructor of another index", PLC.Constr 1 [PLC.I 42])
            ,
                ( "a constructor with another number of fields"
                , PLC.Constr 0 [PLC.I 42, PLC.I 43]
                )
            , ("a field of the wrong kind", PLC.Constr 0 [PLC.B (BS.pack [1, 2])])
            ]
            $ \(what, datum) ->
                it
                    ( "shows the datum raw with one line saying it does not match: " <> what
                    )
                    $ do
                        block <-
                            blockUnder
                                (Just orderRules)
                                (atScript 13 (inlineDatum (dataOf datum)))
                        underOutput 0 block `shouldBe` [rawLine datum, mismatchLine]
        it
            "says the mismatch under the output it concerns and not under the one that matches"
            $ do
                block <-
                    blockUnder
                        (Just orderRules)
                        ( withOutputs
                            14
                            [ scriptOutput 7 & datumTxOutL .~ inlineDatum (dataOf (PLC.I 1))
                            , scriptOutput 7 & datumTxOutL .~ inlineDatum goodOrder
                            ]
                        )
                underOutput 0 block `shouldBe` [rawLine (PLC.I 1), mismatchLine]
                underOutput 1 block `shouldBe` ["    datum: " <> orderTyped 42]

-- * mismatched-datum-flow-shown

{- | A datum that does not match the blueprint of its script leaves the
asset flow shown: the signer reads the flow of the transaction as for
any other, and under the output the datum raw with the line saying it
does not match.
-}
mismatchedFlow :: Spec
mismatchedFlow = describe
    "a datum that does not match its blueprint still shows the asset flow"
    $ do
        let flowOf datum = do
                block <-
                    blockUnder
                        (Just orderRules)
                        (atScript 15 (inlineDatum (dataOf datum)))
                pure (underOutput 0 block, block)
            flowShown block = do
                filter (isPrefixOf "  asset flow cannot be shown") block
                    `shouldBe` []
                block `shouldSatisfy` any (isPrefixOf "  fee\t")
                block `shouldSatisfy` any (isPrefixOf "  output\t")
        forM_
            [ ("an integer where the blueprint has a constructor", PLC.I 1)
            , ("a constructor of another index", PLC.Constr 1 [PLC.I 42])
            ,
                ( "a constructor with another number of fields"
                , PLC.Constr 0 [PLC.I 42, PLC.I 43]
                )
            , ("a field of the wrong kind", PLC.Constr 0 [PLC.B (BS.pack [1, 2])])
            ]
            $ \(what, datum) ->
                it ("shows the flow rows beside the mismatch: " <> what) $ do
                    (underDatum, block) <- flowOf datum
                    underDatum `shouldBe` [rawLine datum, mismatchLine]
                    flowShown block
        it "shows the same rows under a datum that matches" $ do
            (_, block) <- flowOf (PLC.Constr 0 [PLC.I 42])
            flowShown block

-- * datum-hash-shown

byHash :: Spec
byHash = describe
    "a datum by hash shows the hash, and the datum when the witnesses carry it"
    $ do
        let hash = datumHashHex goodOrder
        it
            "shows the hash the ledger computes, and nothing else, when the witnesses do not carry it"
            $ do
                block <-
                    blockUnder (Just orderRules) (atScript 20 (hashedDatum goodOrder))
                underOutput 0 block `shouldBe` [hashLine hash]
        it "shows the datum of the witnesses typed, marked as taken from them" $ do
            block <-
                blockUnder
                    (Just orderRules)
                    (withDatumWitness goodOrder (atScript 21 (hashedDatum goodOrder)))
            underOutput 0 block
                `shouldBe` [hashLine hash, witnessLine (orderTyped 42)]
        it
            "shows the datum of the witnesses raw when the package types nothing there"
            $ do
                block <-
                    blockUnder
                        Nothing
                        (withDatumWitness goodOrder (atScript 22 (hashedDatum goodOrder)))
                underOutput 0 block
                    `shouldBe` [hashLine hash, witnessLine (renderData (plutus goodOrder))]
        it "shows only the hash when the witnesses carry another datum" $ do
            let other = dataOf (PLC.I 99)
            block <-
                blockUnder
                    (Just orderRules)
                    (withDatumWitness other (atScript 23 (hashedDatum goodOrder)))
            underOutput 0 block `shouldBe` [hashLine hash]
        it "gives each of two outputs its own hash and its own datum" $ do
            let one = dataOf (PLC.Constr 0 [PLC.I 1])
                two = dataOf (PLC.Constr 0 [PLC.I 2])
                three = dataOf (PLC.Constr 0 [PLC.I 3])
            block <-
                blockUnder
                    (Just orderRules)
                    ( withDatumWitnesses [one, two] $
                        withOutputs
                            24
                            [ scriptOutput 7 & datumTxOutL .~ hashedDatum one
                            , scriptOutput 7 & datumTxOutL .~ hashedDatum two
                            , scriptOutput 7 & datumTxOutL .~ hashedDatum three
                            ]
                    )
            underOutput 0 block
                `shouldBe` [hashLine (datumHashHex one), witnessLine (orderTyped 1)]
            underOutput 1 block
                `shouldBe` [hashLine (datumHashHex two), witnessLine (orderTyped 2)]
            underOutput 2 block `shouldBe` [hashLine (datumHashHex three)]
        it
            "attributes a witness to the output whose hash it matches, whatever the order"
            $ do
                let one = dataOf (PLC.Constr 0 [PLC.I 1])
                    two = dataOf (PLC.Constr 0 [PLC.I 2])
                block <-
                    blockUnder
                        (Just orderRules)
                        ( withDatumWitnesses [one, two] $
                            withOutputs
                                26
                                [ scriptOutput 7 & datumTxOutL .~ hashedDatum two
                                , scriptOutput 7 & datumTxOutL .~ hashedDatum one
                                ]
                        )
                underOutput 0 block
                    `shouldBe` [hashLine (datumHashHex two), witnessLine (orderTyped 2)]
                underOutput 1 block
                    `shouldBe` [hashLine (datumHashHex one), witnessLine (orderTyped 1)]
        it "shows the datum hash of the collateral return" $ do
            block <-
                blockUnder
                    (Just orderRules)
                    (collateralReturnAt 25 (hashedDatum goodOrder))
            underCollateralReturn block `shouldBe` [hashLine hash]

-- * no-datum-stated

absent :: Spec
absent = describe "an output with no datum shows nothing more" $ do
    it "adds no line under it, and no line of the view speaks of a datum" $ do
        block <- blockUnder (Just orderRules) (atScript 30 noDatum)
        underOutput 0 block `shouldBe` []
        filter (isInfixOf "datum") block `shouldBe` []
    it "adds none under the collateral return" $ do
        block <- blockUnder (Just orderRules) (collateralReturnAt 31 noDatum)
        underCollateralReturn block `shouldBe` []
    it "leaves a datum of another output where it is" $ do
        block <-
            blockUnder
                (Just orderRules)
                ( withOutputs
                    32
                    [ scriptOutput 7 & datumTxOutL .~ noDatum
                    , scriptOutput 7 & datumTxOutL .~ inlineDatum goodOrder
                    ]
                )
        underOutput 0 block `shouldBe` []
        underOutput 1 block `shouldBe` ["    datum: " <> orderTyped 42]

-- * terminal-safe

terminalSafe :: Spec
terminalSafe = describe "no datum text moves the terminal" $ do
    it "writes the bytes of a datum in hex, whatever they are" $ do
        let hostile =
                PLC.Constr
                    0
                    [ PLC.B
                        (BS.pack [0x1b, 0x5b, 0x33, 0x31, 0x6d, 0x07, 0xe2, 0x80, 0xae, 0x0a])
                    ]
        block <-
            blockUnder Nothing (atScript 40 (inlineDatum (dataOf hostile)))
        underOutput 0 block `shouldBe` [rawLine hostile]
        forM_ block $ \line ->
            T.unpack (independentVisible (T.pack line)) `shouldBe` line
    it
        "filters the field names a blueprint gives, and shows the values in hex"
        $ do
            titles <- fieldTitles hostileBlueprint "Hostile"
            let secret = BS.pack [0x1b, 0x07, 0xe2, 0x80, 0xae]
                datum = PLC.Constr 0 [PLC.I 5, PLC.B secret]
            block <-
                blockUnder
                    (Just hostileRules)
                    (atScript 41 (inlineDatum (dataOf datum)))
            case titles of
                [raw, plain] -> do
                    -- the raw title does carry what the filter must remove
                    T.unpack (independentVisible (T.pack raw)) `shouldNotBe` raw
                    -- the title carries a tab, which the filter keeps and a datum line must not
                    raw `shouldSatisfy` elem '\t'
                    underOutput 0 block
                        `shouldBe` [ "    datum: Constr 0 {"
                                        <> map noTab (T.unpack (independentVisible (T.pack raw)))
                                        <> ": 5, "
                                        <> plain
                                        <> ": 0x"
                                        <> hexOf secret
                                        <> "}"
                                   ]
                other -> expectationFailure ("not the two titles: " <> show other)
            forM_ block $ \line ->
                T.unpack (independentVisible (T.pack line)) `shouldBe` line
            concat (underOutput 0 block) `shouldNotSatisfy` elem '\t'
  where
    noTab c = if c == '\t' then ' ' else c

-- * the process

{- | The view of a bundle whose outputs cover every case, as @cwt sign@
writes it on standard error, compared with the recorded golden.
-}
processView :: Spec
processView = describe "the view cwt sign writes" $ do
    it
        "is the recorded view of a transaction whose outputs cover every datum case"
        $ do
            run <- datumRun
            runExit run `shouldBe` ExitFailure 25
            runOut run `shouldBe` ""
            golden <- readFile datumGoldenFile
            asBefore (runErr run) `shouldReturn` golden
            -- the golden is not a record of a view that lost a case
            let ls = lines golden
            ls `shouldSatisfy` any (isPrefixOf "    datum: Constr 0 {deadline: ")
            ls `shouldSatisfy` any (isPrefixOf "    datum: Constr 9 [")
            ls `shouldSatisfy` any (isPrefixOf "    datum hash: ")
            ls `shouldSatisfy` any (isPrefixOf "    datum (from the witnesses): ")

-- | The golden of the view of the datum transaction.
datumGoldenFile :: FilePath
datumGoldenFile =
    "test" </> "fixtures" </> "signer-view" </> "datum-view.golden.txt"

{- | @cwt sign@ on a bundle of the transaction whose outputs are: a typed
booking, a raw inline datum at another script, a datum by hash that the
witnesses carry, a datum by hash that they do not, and an output with no datum; under the package that
types the order script by the booking blueprint.
-}
datumRun :: IO Run
datumRun = withTempDir "datum-view" $ \dir -> do
    let bundleFile = dir </> "bundle.json"
        rulesDir = dir </> "rules"
        carried = dataOf (booking 3)
        absentFromWitnesses = dataOf (booking 4)
        tx =
            withDatumWitness carried $
                withOutputs
                    50
                    [ scriptOutput 7 & datumTxOutL .~ inlineDatum (dataOf (booking 1))
                    , scriptOutput 9
                        & datumTxOutL
                            .~ inlineDatum
                                ( dataOf
                                    ( PLC.Constr
                                        9
                                        [PLC.I 7, PLC.B (BS.pack [0xde, 0xad])]
                                    )
                                )
                    , scriptOutput 7 & datumTxOutL .~ hashedDatum carried
                    , scriptOutput 7 & datumTxOutL .~ hashedDatum absentFromWitnesses
                    , keyOutputOf fixedKey 20_000_000
                    ]
    _ <- writeRuleSet rulesDir bookingRules
    writeValue bundleFile (bundleJsonV1 [tx])
    signViewRun (Just rulesDir) (show magic) bundleFile

-- | Plutus data as the ledger carries it in a datum.
dataOf :: PLC.Data -> Data ConwayEra
dataOf = Data

-- | The plutus data a ledger datum carries.
plutus :: Data ConwayEra -> PLC.Data
plutus (Data datum) = datum

-- | The transaction carrying exactly the datums given among its witnesses.
withDatumWitnesses :: [Data ConwayEra] -> ConwayTx -> ConwayTx
withDatumWitnesses datums tx =
    tx
        & witsTxL . datsTxWitsL
            .~ TxDats (Map.fromList [(hashData d, d) | d <- datums])
