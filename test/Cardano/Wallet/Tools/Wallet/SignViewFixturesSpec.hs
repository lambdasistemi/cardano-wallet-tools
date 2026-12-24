{-# LANGUAGE DataKinds #-}

{- |
Module      : Cardano.Wallet.Tools.Wallet.SignViewFixturesSpec
Description : The first lines of the recorded treasury and vendor bundles
License     : Apache-2.0

The figures of the first lines of two recorded mainnet bundles, computed
here from the ledger's decoding of the bundle's transactions and producers,
and compared with what @cwt sign@ writes. The expected block is built
from these figures by the rules of the specification, not read from the
program.
-}
module Cardano.Wallet.Tools.Wallet.SignViewFixturesSpec (spec) where

import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Address
    ( Addr (..)
    , decodeAddrEither
    , serialiseAddr
    )
import Cardano.Ledger.Api.Tx (bodyTxL)
import Cardano.Ledger.Api.Tx.Body
    ( feeTxBodyL
    , inputsTxBodyL
    , mintTxBodyL
    , outputsTxBodyL
    , treasuryDonationTxBodyL
    )
import Cardano.Ledger.Api.Tx.Out (TxOut, addrTxOutL, valueTxOutL)
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Hashes (ScriptHash (..))
import Cardano.Ledger.Mary.Value
    ( AssetName (..)
    , MaryValue (..)
    , MultiAsset
    , PolicyID (..)
    , flattenMultiAsset
    )
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , BundleTransaction (..)
    , Producer (..)
    , decodeBundle
    )
import Cardano.Wallet.Tools.Ledger.Envelope
    ( decodeTransactionEnvelope
    )
import Codec.Binary.Bech32 qualified as Bech32
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Foldable (toList)
import Data.List (intercalate, nub, partition)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text qualified as T
import Lens.Micro ((^.))
import Support.BeforeSigning (asBefore)
import Support.Ledger (hexOf)
import Support.Resolution (outRef)
import Support.SignView
import Support.SignViewFlow
import Support.Wallet (Run (..))
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

-- | The treasury's tab-separated rows as they were before the change.
recordedRows :: FilePath
recordedRows =
    "test"
        </> "fixtures"
        </> "signer-view"
        </> "machine-rows-treasury-view.txt"

{- | The tab-separated rows of each recorded view before the change, with
the golden file of that view.
-}
machineRows :: [(FilePath, FilePath)]
machineRows =
    [ ( fixtures </> "signer-view" </> ("machine-rows-" <> name <> ".txt")
      , fixtures </> directory </> (name <> ".golden.txt")
      )
    | (directory, name) <-
        [ ("signer-view", "treasury-view")
        , ("signer-view", "datum-view")
        , ("signer-view", "redeemers-no-rules")
        , ("signer-view", "redeemers-none-under-rules")
        , ("signer-view", "scripts-view")
        , ("signer-view", "treasury-own-view")
        , ("signer-view", "vendor-own-view")
        , ("local-overlay", "view-with-local")
        , ("local-overlay", "view-without-local")
        ]
    ]
  where
    fixtures = "test" </> "fixtures"

-- | The addresses of the outputs a transaction spends and pays.
addressesOf :: Decoded -> [String]
addressesOf d =
    nub
        [ bech32Of (out ^. addrTxOutL)
        | out <- spentOutputs d <> paidOutputs d
        ]

vendorBundleFile :: FilePath
vendorBundleFile = "test" </> "fixtures" </> "signer-view" </> "vendor-bundle.json"

-- | The view of the vendor bundle with no rule set.
vendorGoldenFile :: FilePath
vendorGoldenFile =
    "test" </> "fixtures" </> "signer-view" </> "vendor-view.golden.txt"

-- | What a bundle's one transaction spends and pays, by the ledger.
data Decoded = Decoded
    { spentOutputs :: [TxOut ConwayEra]
    -- ^ in the order of the body's inputs
    , paidOutputs :: [TxOut ConwayEra]
    , paidFee :: Integer
    , paidDonation :: Integer
    , paidMint :: [(String, Integer)]
    , listedSigners :: [Addr]
    -- ^ the addresses of the bundle's signer list, in its order
    }

decoded :: FilePath -> IO Decoded
decoded path = do
    raw <- BS.readFile path
    bundle <- either (fail . show) pure (decodeBundle raw)
    let tx t = either fail pure (decodeTransactionEnvelope t)
    target <-
        tx . bundleTxEnvelope $
            case toList (bundleTransactions bundle) of
                [t] -> t
                _ -> error "one transaction expected"
    producers <-
        mapM
            (tx . producerEnvelope)
            (fromMaybe [] (bundleProducers bundle))
    let made =
            Map.fromList
                [ (outRef p n, out)
                | p <- producers
                , (n, out) <- zip [0 ..] (toList (p ^. bodyTxL . outputsTxBodyL))
                ]
        Coin f = target ^. bodyTxL . feeTxBodyL
        Coin g = target ^. bodyTxL . treasuryDonationTxBodyL
    pure
        Decoded
            { spentOutputs =
                [ made Map.! ref
                | ref <- Set.toAscList (target ^. bodyTxL . inputsTxBodyL)
                ]
            , paidOutputs = toList (target ^. bodyTxL . outputsTxBodyL)
            , paidFee = f
            , paidDonation = g
            , paidMint = assetsOf (target ^. bodyTxL . mintTxBodyL)
            , listedSigners = map addressOfBech32 (toList (bundleSigners bundle))
            }
  where
    addressOfBech32 spelling =
        fromMaybe (error ("not an address: " <> T.unpack spelling)) $ do
            (_, part) <-
                either (const Nothing) Just (Bech32.decodeLenient spelling)
            bytes <- Bech32.dataPartToBytes part
            either (const Nothing) Just (decodeAddrEither bytes)

{- | An owner no file names: its address, and its place in the signer list
when a listed signer has its payment key.
-}
listedUnnamed :: Decoded -> Addr -> String
listedUnnamed d address =
    bech32Of address <> " (unnamed)" <> case places of
        [] -> ""
        _ -> " [bundle signer " <> intercalate ", " places <> "]"
  where
    places =
        [ show place
        | (place, signer) <- zip [1 :: Int ..] (listedSigners d)
        , credentialOf signer == credentialOf address
        ]

-- | One owner's figures, by the payment credential of its addresses.
data Holding = Holding
    { holder :: Addr
    , received :: (Integer, Map.Map String Integer)
    , spentBy :: (Integer, Map.Map String Integer)
    }

-- | The payment part of an address, apart from its stake part.
credentialOf :: Addr -> String
credentialOf = \case
    Addr _ credential _ -> show credential
    address -> show address

figures :: TxOut ConwayEra -> (Integer, Map.Map String Integer)
figures out = (lovelace, Map.fromListWith (+) (assetsOf assets))
  where
    MaryValue (Coin lovelace) assets = out ^. valueTxOutL

assetsOf :: MultiAsset -> [(String, Integer)]
assetsOf assets =
    [ (hexOf (hashToBytes hash) <> "." <> hexOf (SBS.fromShort name), n)
    | (PolicyID (ScriptHash hash), AssetName name, n) <-
        flattenMultiAsset assets
    ]

plus
    :: (Integer, Map.Map String Integer)
    -> (Integer, Map.Map String Integer)
    -> (Integer, Map.Map String Integer)
plus (a, x) (b, y) = (a + b, Map.unionWith (+) x y)

netAda :: Holding -> Integer
netAda h = fst (received h) - fst (spentBy h)

netTokens :: Holding -> Map.Map String Integer
netTokens h =
    Map.filter
        (/= 0)
        (Map.unionWith (+) (snd (received h)) (negate <$> snd (spentBy h)))

-- | The owners, in order of first appearance, the fee payer last.
owners :: Decoded -> ([Holding], Maybe String)
owners d = (others <> payers, fmap (credentialOf . holder) (lone marks))
  where
    addresses =
        map (^. addrTxOutL) (spentOutputs d <> paidOutputs d)
    credentials = nub (map credentialOf addresses)
    holding c address =
        Holding
            { holder = address
            , spentBy = total c (spentOutputs d)
            , received = total c (paidOutputs d)
            }
    total c outs =
        foldr
            (plus . figures)
            (0, Map.empty)
            [o | o <- outs, credentialOf (o ^. addrTxOutL) == c]
    all' =
        [ holding c address
        | c <- credentials
        , address : _ <- [[a | a <- addresses, credentialOf a == c]]
        ]
    marks =
        [ h | h <- all', netAda h == negate (paidFee d), Map.null (netTokens h)
        ]
    lone = \case
        [h] -> Just h
        _ -> Nothing
    (payers, others) =
        partition
            ( \h ->
                Just (credentialOf (holder h))
                    == fmap (credentialOf . holder) (lone marks)
            )
            all'

-- | How the name of a token is shown after its id.
quoted :: String -> String
quoted asset
    | "0014df105553444d" `elemSuffix` asset = asset <> " \"USDM\""
    | otherwise = asset
  where
    elemSuffix suffix s = reverse suffix == take (length suffix) (reverse s)

expectedBlock :: (Addr -> String) -> Decoded -> [String]
expectedBlock name d =
    flowStart : concatMap owner list <> [note | any tokenBearing list]
  where
    (list, payer) = owners d
    tokenBearing h = not (Map.null (snd (spentBy h) <> snd (received h)))
    note =
        "    token names are as the token writes them and units are raw:"
            <> " neither the name nor a decimal scale is verified"
    owner h =
        ( "    "
            <> amount (netAda h)
            <> name (holder h)
            <> ( if payer == Just (credentialOf (holder h)) then " (fee payer)" else ""
               )
        )
            : [ "      ADA: spends "
                <> adaFigure (fst (spentBy h))
                <> ", receives "
                <> adaFigure (fst (received h))
              | fst (spentBy h) > 0
              , fst (received h) > 0
              ]
                <> [ tokenLine h t
                   | t <- Map.keys (Map.union (snd (spentBy h)) (snd (received h)))
                   ]
    amount 0 = "no net change in ADA  "
    amount n = signedAdaFigure n <> " ADA  "
    tokenLine h t =
        let s = Map.findWithDefault 0 t (snd (spentBy h))
            r = Map.findWithDefault 0 t (snd (received h))
            amounts =
                " (spends "
                    <> grouped s
                    <> " units, receives "
                    <> grouped r
                    <> " units)"
            shown
                | r == s = "no net change" <> amounts
                | s > 0 && r > 0 = signedUnits (r - s) <> amounts
                | otherwise = signedUnits (r - s)
        in  "      token " <> quoted t <> ": " <> shown

bech32Of :: Addr -> String
bech32Of address =
    T.unpack $
        Bech32.encodeLenient
            (either (error . show) id (Bech32.humanReadablePartFromText "addr"))
            (Bech32.dataPartFromBytes (serialiseAddr address))

spec :: Spec
spec = describe "the first lines of the recorded mainnet bundles" $ do
    it
        "treasury: the network first, then the owners with the ledger's figures"
        $ do
            d <- decoded treasuryBundleFile
            let (list, _) = owners d
                labels =
                    [ (credentialOf (holder h), label)
                    | (h, label) <-
                        zip list ["network_compliance treasury", "core_development treasury"]
                    ]
                name address =
                    fromMaybe
                        (listedUnnamed d address)
                        (lookup (credentialOf address) labels)
            -- the figures of the specification, from the ledger's decoding
            map netAda list
                `shouldBe` [-409_100_000_000, 409_100_000_000, -1_447_789]
            run <- treasuryRun
            runExit run `shouldBe` ExitFailure 25
            let ls = lines (runErr run)
            take 1 ls `shouldBe` ["network: Mainnet · real ADA"]
            netBlock ls `shouldBe` expectedBlock name d
            ls
                `shouldContain` [ "  valid from: any time"
                                , "  valid until: before 2026-12-25 21:44:50 UTC (slot 206668799, exclusive)"
                                , "  fee 1.447789 ADA"
                                ]
    it "vendor, with no rule set: the owners by their whole addresses" $ do
        d <- decoded vendorBundleFile
        let (list, _) = owners d
        map netAda list `shouldBe` [-1_189_560, 1_189_560, -516_750]
        map (Map.elems . netTokens) list
            `shouldBe` [[-18_750_000_000], [18_750_000_000], []]
        run <- signViewRun Nothing treasuryMagic vendorBundleFile
        runExit run `shouldBe` ExitFailure 25
        let ls = lines (runErr run)
        take 1 ls `shouldBe` ["network: Mainnet · real ADA"]
        netBlock ls `shouldBe` expectedBlock (listedUnnamed d) d
        golden <- readUtf8 vendorGoldenFile
        asBefore (runErr run) `shouldReturn` golden
    it
        "the ledger accepted both, so the lines each view shows add up, with no difference line"
        $ forM_
            [ (treasuryBundleFile, treasuryRun)
            ,
                ( vendorBundleFile
                , signViewRun Nothing treasuryMagic vendorBundleFile
                )
            ]
        $ \(file, view) -> do
            d <- decoded file
            shown <- readFigures . netBlock . lines . runErr <$> view
            shown `shouldSatisfy` (not . null)
            shown
                `shouldSatisfy` balances (paidFee d) (paidDonation d) (paidMint d)
    it "spells the treasury's addresses as the recorded view did" $ do
        d <- decoded treasuryBundleFile
        rows <- readUtf8 recordedRows
        let fields = words rows
        addressesOf d `shouldSatisfy` (not . null)
        forM_ (addressesOf d) $ \address -> fields `shouldContain` [address]
    it "spells the vendor's addresses as the view's rows do" $ do
        d <- decoded vendorBundleFile
        run <- signViewRun Nothing treasuryMagic vendorBundleFile
        addressesOf d `shouldSatisfy` (not . null)
        forM_ (addressesOf d) $ \address ->
            words (runErr run) `shouldContain` [address]
    forM_ machineRows $ \(recorded, golden) ->
        it ("keeps the tab-separated rows of " <> golden) $ do
            rowsThen <- lines <$> readUtf8 recorded
            now <- lines <$> readUtf8 golden
            rowsThen `shouldSatisfy` (not . null)
            filter ('\t' `elem`) now `shouldBe` rowsThen
