{- |
Module      : Cardano.Wallet.Tools.Ledger.SignViewDatesSpec
Description : The network by name, the deadline as a date, amounts in ADA
License     : Apache-2.0

The dates are anchors that do not come from the code under test: the
three starts of the public networks, mainnet slots whose dates are on
record (epoch 300, the Conway hard fork) and both sides of the Byron
boundaries. Amounts are spelled by an oracle written beside the specs.
-}
module Cardano.Wallet.Tools.Ledger.SignViewDatesSpec (spec) where

import Cardano.Ledger.BaseTypes (StrictMaybe (..))
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway.TxCert
    ( ConwayDelegCert (..)
    , ConwayGovCert (..)
    , ConwayTxCert (..)
    )
import Cardano.Ledger.TxIn (TxIn)
import Cardano.Wallet.Tools.Ledger.Bundle (Bundle)
import Control.Monad (forM_)
import Data.List (isInfixOf, isPrefixOf)
import Data.Word (Word32, Word64)
import Lens.Micro ((&))
import Support.Ledger (ConwayTx, hexOf)
import Support.Resolution
    ( References (..)
    , byronTxOut
    , outRef
    , produces
    , refText
    , targetOf
    )
import Support.SignView
import Support.SignViewFlow
import Support.SignViewScripts
    ( accountOf
    , credentialBytes
    , keyCredential
    , scriptCredential
    , withCertificates
    , withWithdrawals
    )
import Test.Hspec

spec :: Spec
spec = describe
    "the signer's view names the network, the deadline and amounts"
    $ do
        networkNames
        validityDates
        amountsInAda

-- | The view of a transaction in a version 1 bundle on a network.
viewOn :: Word32 -> ConwayTx -> [String]
viewOn magic' = bundleView Nothing . onMagic magic' . v1Bundle . pure

-- * network-named-first

networkNames :: Spec
networkNames = describe "its first line names the network"
    $ forM_
        [ (764824073, "network: Mainnet · real ADA")
        , (1, "network: Preprod")
        , (2, "network: Preview")
        , (4, "network: Development network (magic 4)")
        , (42, "network: Development network (magic 42)")
        , (764824072, "network: Development network (magic 764824072)")
        ]
    $ \(magic', expected) ->
        it (show magic') $
            take 1 (viewOn magic' plainTx) `shouldBe` [expected]

-- * deadline-as-date and slots-to-utc

anchors :: [(Word32, Word64, String)]
anchors =
    [ (mainnetNumber, 0, "2017-09-23 21:44:51")
    , (mainnetNumber, 4492799, "2020-07-29 21:44:31")
    , (mainnetNumber, 4492800, "2020-07-29 21:44:51")
    , (mainnetNumber, 4492801, "2020-07-29 21:44:52")
    , (mainnetNumber, 39916800, "2021-09-12 21:44:51")
    , (mainnetNumber, 44236800, "2021-11-01 21:44:51")
    , (mainnetNumber, 133660800, "2024-09-01 21:44:51")
    , (mainnetNumber, 206668799, "2026-12-25 21:44:50")
    , (1, 0, "2022-06-01 00:00:00")
    , (1, 86399, "2022-06-20 23:59:40")
    , (1, 86400, "2022-06-21 00:00:00")
    , (1, 86401, "2022-06-21 00:00:01")
    , (2, 0, "2022-10-25 00:00:00")
    , (2, 86400, "2022-10-26 00:00:00")
    ]

validityDates :: Spec
validityDates = describe "validity bounds are UTC dates" $ do
    forM_ anchors $ \(magic', slot, date) ->
        it (show magic' <> " slot " <> show slot <> " is " <> date) $ do
            let ls = viewOn magic' (withValidity (Just slot) (Just slot) plainTx)
                shown = date <> " UTC (slot " <> show slot
            ls `shouldContain` ["  valid from: " <> shown <> ", inclusive)"]
            ls
                `shouldContain` ["  valid until: before " <> shown <> ", exclusive)"]
    it
        "says any time and no deadline without bounds, after the block and before the fee"
        $ do
            let ls = viewOn mainnetNumber (withValidity Nothing Nothing plainTx)
            dropWhile (not . isPrefixOf "  net flow") ls
                `shouldSatisfy` isPrefixOf
                    [ "  net flow by owner: cannot be computed, the bundle does not carry the outputs this transaction spends"
                    , "  valid from: any time"
                    , "  valid until: no deadline"
                    , "  fee 1.000000 ADA"
                    ]
            ls `shouldSatisfy` (not . any ("invalid " `isInfixOf`))
    it
        "keeps the slot on a development network and says why there is no date"
        $ do
            let ls = viewOn 42 (withValidity (Just 5) (Just 9) plainTx)
                why =
                    "; the date cannot be established offline on a development network)"
            ls `shouldContain` ["  valid from: slot 5 (inclusive" <> why]
            ls `shouldContain` ["  valid until: before slot 9 (exclusive" <> why]
    it "places the validity lines right after the block" $ do
        let world =
                emptyWorld
                    { spent = [paying (keyAt 1) 2_000_000 []]
                    , paid = [paying (keyAt 2) 1_800_000 []]
                    , fee = 200_000
                    }
            ls = worldView Nothing 42 world
            block = netBlock ls
        case reverse block of
            [] -> expectationFailure "there is no block"
            end : _ ->
                take 2 (drop 1 (dropWhile (/= end) ls))
                    `shouldBe` [ "  valid from: any time"
                               , "  valid until: before slot 5000 (exclusive; the date cannot be established offline on a development network)"
                               ]

-- * amounts-in-ada

producerOfOne :: Int -> Integer -> ConwayTx
producerOfOne n lovelace = produces n [paying (keyAt 1) lovelace []]

{- | A transaction with every row that shows an amount: fee, donation,
outputs, inputs (one at a Byron address), collateral, total collateral,
collateral return, a reference input, certificates with a deposit and a
refund, and a withdrawal.
-}
everyRow :: (Bundle, (TxIn, TxIn, TxIn, TxIn))
everyRow =
    ( v2Bundle [target] [first, second, third, fourth]
    , (spending, byron, collateral, reference)
    )
  where
    first = producerOfOne 1 9_000_123_456
    second = produces 2 [byronTxOut 1_500_000]
    third = producerOfOne 3 4_000_000
    fourth = producerOfOne 4 2_500_000
    spending = outRef first 0
    byron = outRef second 0
    collateral = outRef third 0
    reference = outRef fourth 0
    target =
        targetOf
            (References [spending, byron] [collateral] [reference])
            [paying (keyAt 2) 1_234_000_000 []]
            & withFee 1_447_789
            & withDonation 13_200_000
            & withTotalCollateral 2_171_684
            & withCollateralReturn (paying (keyAt 3) 1_828_316 [])
            & withCertificates
                [ ConwayTxCertDeleg
                    (ConwayRegCert (keyCredential 0x31) (SJust (Coin 2_000_000)))
                , ConwayTxCertDeleg
                    (ConwayUnRegCert (scriptCredential 0x32) (SJust (Coin 2_000_000)))
                , ConwayTxCertGov
                    (ConwayRegDRep (keyCredential 0x33) (Coin 500_000_000) SNothing)
                ]
            & withWithdrawals [(accountOf (keyCredential 0x41), 3_500_000)]

amountsInAda :: Spec
amountsInAda = describe "every row a person reads is in ADA" $ do
    let (bundle, (spending, byron, collateral, reference)) = everyRow
        ls = bundleView Nothing bundle
        ada = adaFigure
        row address lovelace =
            spelled address
                <> " (unnamed) "
                <> ada lovelace
                <> " ADA, 0 assets"
        cred seed =
            hexOf (credentialBytes (keyCredential seed)) <> " (unnamed)"
    forM_
        [ ("fee", "  fee " <> ada 1_447_789 <> " ADA")
        , ("donation", "  donation " <> ada 13_200_000 <> " ADA")
        , ("output", "  output 0: " <> row (keyAt 2) 1_234_000_000)
        ,
            ( "total collateral"
            , "  total collateral: " <> ada 2_171_684 <> " ADA"
            )
        ,
            ( "collateral return"
            , "  collateral return: " <> row (keyAt 3) 1_828_316
            )
        ,
            ( "input"
            , "    " <> refText spending <> " " <> row (keyAt 1) 9_000_123_456
            )
        ,
            ( "byron input"
            , "    " <> refText byron <> " " <> row byronAt 1_500_000
            )
        ,
            ( "collateral input"
            , "    " <> refText collateral <> " " <> row (keyAt 1) 4_000_000
            )
        ,
            ( "reference input"
            , "    " <> refText reference <> " " <> row (keyAt 1) 2_500_000
            )
        ,
            ( "deposit"
            , "    0: registration key "
                <> cred 0x31
                <> ", deposit "
                <> ada 2_000_000
                <> " ADA"
            )
        ,
            ( "refund"
            , "    1: deregistration script "
                <> hexOf (credentialBytes (scriptCredential 0x32))
                <> " (unnamed), refund "
                <> ada 2_000_000
                <> " ADA"
            )
        ,
            ( "drep deposit"
            , "    2: DRep registration key "
                <> cred 0x33
                <> ", deposit "
                <> ada 500_000_000
                <> " ADA"
            )
        ,
            ( "withdrawal"
            , "    "
                <> stakeSpelled 0x41
                <> " (unnamed) "
                <> ada 3_500_000
                <> " ADA"
            )
        ,
            ( "byron address line"
            , "  input "
                <> refText byron
                <> ": Byron address "
                <> spelled byronAt
                <> " (unnamed), "
                <> ada 1_500_000
                <> " ADA"
            )
        ]
        $ \(what, expected) ->
            it what $ ls `shouldContain` [expected]
    it "leaves raw lovelace to the tab-separated rows alone" $ do
        let people = [l | l <- ls, '\t' `notElem` l]
        filter ("lovelace" `isInfixOf`) people `shouldBe` []
        filter (isPrefixOf "  input\t") ls `shouldSatisfy` (not . null)
