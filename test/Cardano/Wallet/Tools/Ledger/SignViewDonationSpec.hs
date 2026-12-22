{- |
Module      : Cardano.Wallet.Tools.Ledger.SignViewDonationSpec
Description : The signer's view shows the treasury donation
License     : Apache-2.0

A transaction that donates to the treasury (body field 22) shows the
donation beside the fee, once as a line of the body and once as the
asset-flow row the rule library writes, and the donation is counted
among what leaves the signer's funds. A copy of a transaction that
differs only by a larger donation no longer has the view of the honest
one.

Every transaction is built with the ledger. Every expected number is
read from the transaction by the ledger's own lenses, and every
identity by the hashing primitive over the transaction's bytes, never
copied from the view under test. The sums of the flow rows are taken
from the rows the view prints.
-}
module Cardano.Wallet.Tools.Ledger.SignViewDonationSpec (spec) where

import Cardano.Ledger.Api.Tx (bodyTxL)
import Cardano.Ledger.Api.Tx.Body
    ( feeTxBodyL
    , treasuryDonationTxBodyL
    )
import Cardano.Ledger.Coin (Coin (..))
import Control.Monad (forM_)
import Data.List (isPrefixOf)
import Lens.Micro ((&), (^.))
import Support.Ledger
import Support.Resolution
    ( keyOutput
    , outRef
    , produces
    , spendsOnly
    , targetOf
    )
import Support.SignView
import Support.SignViewFlow (adaFigure)
import Test.Hspec

spec :: Spec
spec = describe "the signer's view shows the treasury donation" $ do
    donationLine
    noDonationNoLine
    countedInOwnFlow
    donationCopyDiffers

-- | Donations of different sizes: a lovelace, and two that differ by 10 ada.
donations :: [Integer]
donations = [1, 13_200_000, 23_200_000]

-- | What the transaction pays as the fee, read from its body.
feeOf :: ConwayTx -> Integer
feeOf tx = let Coin n = tx ^. bodyTxL . feeTxBodyL in n

-- | What the transaction donates, read from its body.
donatedBy :: ConwayTx -> Integer
donatedBy tx = let Coin n = tx ^. bodyTxL . treasuryDonationTxBodyL in n

-- | The lines of the one transaction of a view of it.
blockOf :: [String] -> [String]
blockOf ls = case blocksOf ls of
    b : _ -> b
    [] -> error "no transaction in the view"

-- | The line the view writes for a fee, or for a donation.
bodyLine :: String -> Integer -> String
bodyLine name lovelace = "  " <> name <> " " <> adaFigure lovelace <> " ADA"

{- | The row of the block above the body's lines that says what a
transaction of these worlds leaves unaccounted, which its donation moves.
-}
unbalancedLine :: String -> String
unbalancedLine difference =
    "    does not balance: "
        <> difference
        <> " ADA unaccounted, the ledger would refuse it"

-- | The asset-flow row of the fee or the donation of a transaction.
flowRow :: String -> ConwayTx -> Integer -> String
flowRow kind tx lovelace =
    "  "
        <> kind
        <> "\t"
        <> hexOf (identityOf tx)
        <> "\t-\tada\t-\t"
        <> show lovelace
        <> "\t-\tbody"

{- | A line of the view that speaks of a donation: the line of the body or
the row of the asset flow.
-}
isDonation :: String -> Bool
isDonation l =
    "  donation " `isPrefixOf` l || "  donation\t" `isPrefixOf` l

-- | The lines of the view of one transaction in a version 1 bundle.
blockV1 :: ConwayTx -> [String]
blockV1 = blockOf . plainView

-- | The line after the first line that is the one given.
lineAfter :: String -> [String] -> Maybe String
lineAfter line ls = case dropWhile (/= line) ls of
    _ : next : _ -> Just next
    _ -> Nothing

-- | The line after the first line that starts with the prefix given.
afterPrefix :: String -> [String] -> Maybe String
afterPrefix prefix ls = case dropWhile (not . isPrefixOf prefix) ls of
    _ : next : _ -> Just next
    _ -> Nothing

-- * donation-line

donationLine :: Spec
donationLine = describe
    "a transaction that donates shows the donation right after the fee"
    $ forM_ donations
    $ \d -> do
        let tx = plainTx & withDonation d
            block = blockV1 tx
        it
            ( "shows one donation line of "
                <> show d
                <> " lovelace after the fee line"
            )
            $ do
                donatedBy tx `shouldBe` d
                lineAfter (bodyLine "fee" (feeOf tx)) block
                    `shouldBe` Just (bodyLine "donation" d)
                length (filter (isPrefixOf "  donation ") block) `shouldBe` 1
        it
            ( "shows the library's donation row of "
                <> show d
                <> " lovelace after the fee row"
            )
            $ afterPrefix "  fee\t" block
                `shouldBe` Just (flowRow "donation" tx d)

-- * no-donation-no-line

noDonationNoLine :: Spec
noDonationNoLine = describe
    "a transaction without a donation shows no donation line"
    $ do
        it "shows none for a transaction with no donation field" $
            filter isDonation (blockV1 plainTx) `shouldBe` []
        it "shows none for a donation of nothing" $
            filter isDonation (blockV1 (plainTx & withDonation 0))
                `shouldBe` []

-- * counted-in-own-flow

{- | What a transaction leaves of the signer's funds, as the rows print
it. The producer holds what the target spends: the outputs, the fee and
the donation. The target has no withdrawal and no certificate, which
also move value, so the balance holds here and is not claimed anywhere
else.
-}
leavingWorld :: Integer -> Integer -> Integer -> ([String], ConwayTx)
leavingWorld paid fee donated = (blockOf (bundleView Nothing bundle), target)
  where
    producer = produces 41 [keyOutput (paid + fee + donated)]
    target =
        targetOf (spendsOnly [outRef producer 0]) [keyOutput paid]
            & withFee fee
            & withDonation donated
    bundle = v2Bundle [target] [producer]

-- | The cells of a row of the asset flow, tab separated.
cells :: String -> [String]
cells s = case break (== '\t') s of
    (c, _ : rest) -> c : cells rest
    (c, []) -> [c]

-- | The ada of the rows of a kind: the quantity of each.
adaOf :: String -> [String] -> Integer
adaOf kind block =
    sum
        [ read q
        | l <- block
        , "  " `isPrefixOf` l
        , '\t' `elem` l
        , [k, _, _, "ada", _, q, _, _] <- [cells (drop 2 l)]
        , k == kind
        ]

countedInOwnFlow :: Spec
countedInOwnFlow = describe
    "the donation is counted where the view totals what leaves the signer's funds"
    $ forM_ (0 : donations)
    $ \d -> it
        ( "inputs less outputs is the fee and the donation of "
            <> show d
            <> " lovelace"
        )
        $ do
            let (block, target) = leavingWorld 5_000_000 1_000_000 d
                leaving = adaOf "input" block - adaOf "output" block
            leaving `shouldBe` feeOf target + donatedBy target
            adaOf "fee" block + adaOf "donation" block `shouldBe` leaving

-- * donation-copy-differs

{- | The shape of a cardano-keri suspension refutation: the checkpoint it
spends is conserved between the successor, the refuter and the treasury
(@expectRefuted@ in the suspension end-to-end spec). The amounts are the
issue's: 13.2 ada donated, and the copy donates 23.2.
-}
refutation :: Integer -> (ConwayTx, ConwayTx)
refutation donated = (producer, target)
  where
    producer = produces 42 [keyOutput 50_000_000]
    target =
        targetOf
            (spendsOnly [outRef producer 0])
            [keyOutput 30_000_000, keyOutput 5_000_000]
            & withFee 800_000
            & withDonation donated

-- | A view with the identity of the transaction written as a name.
anonymous :: ConwayTx -> [String] -> [String]
anonymous tx = map (replaceAll (hexOf (identityOf tx)) "<id>")

replaceAll :: String -> String -> String -> String
replaceAll needle new = go
  where
    n = length needle
    go [] = []
    go s@(c : rest)
        | needle `isPrefixOf` s = new <> go (drop n s)
        | otherwise = c : go rest

donationCopyDiffers :: Spec
donationCopyDiffers = describe
    "a bundle and a copy differing only by a larger donation have different views"
    $ do
        let (honestProducer, honest) = refutation 13_200_000
            (copyProducer, copy) = refutation 23_200_000
            viewOfTarget producer target =
                anonymous target . blockOf $
                    bundleView Nothing (v2Bundle [target] [producer])
            honestView = viewOfTarget honestProducer honest
            copyView = viewOfTarget copyProducer copy
        it
            "differ once the identities, which a body change always moves, are set aside"
            $ honestView `shouldNotBe` copyView
        it
            "differ in what is unaccounted, the donation line and the donation row, and nowhere else"
            $ do
                filter (`notElem` honestView) copyView
                    `shouldBe` [ unbalancedLine "-9.000000"
                               , bodyLine "donation" 23_200_000
                               , "  donation\t<id>\t-\tada\t-\t23200000\t-\tbody"
                               ]
                filter (`notElem` copyView) honestView
                    `shouldBe` [ unbalancedLine "+1.000000"
                               , bodyLine "donation" 13_200_000
                               , "  donation\t<id>\t-\tada\t-\t13200000\t-\tbody"
                               ]
