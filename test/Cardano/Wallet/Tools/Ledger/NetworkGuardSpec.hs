{- |
Module      : Cardano.Wallet.Tools.Ledger.NetworkGuardSpec
Description : The offline checks refuse an address of the other kind of network
License     : Apache-2.0

A bundle declares a network magic and says nothing else about its
network: its addresses carry one bit of it. The offline checks hold the
two together. Every bundle here is built by the ledger with every address
on the network of its magic, and one place at a time is moved to the other
network; the refusal expected is the exact line, built from the producer's
identity, the producer's address text and the producer's reference text.
Both directions run: a test magic with a mainnet address, and the mainnet
magic with a test address.
-}
module Cardano.Wallet.Tools.Ledger.NetworkGuardSpec (spec) where

import Cardano.Ledger.BaseTypes (Network (..))
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , bundleRefusals
    , renderBundleRefusal
    )
import Control.Monad (forM_)
import Data.Foldable (toList)
import Data.List (isInfixOf, isPrefixOf, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Word (Word32)
import Support.Ledger
    ( fixedKey
    , hexOf
    , identityOf
    , strangerKey
    , thirdKey
    )
import Support.NetworkGuard
import Test.Hspec

-- | The lines the offline checks write for a bundle, sorted.
linesOf :: Bundle -> [String]
linesOf = sort . map renderBundleRefusal . bundleRefusals

-- | The declared magics: both directions, and a second test network.
magics :: [Word32]
magics = testMagics <> [mainnetMagic']

places :: [Place]
places =
    [ OutputAt 0
    , OutputAt 1
    , CollateralReturnAt
    , WithdrawalAt
    , NetworkFieldAt
    ]

spec :: Spec
spec = describe "network guard" $ do
    describe "transaction address" $ do
        forM_ magics $ \magic ->
            forM_ places $ \place ->
                it
                    ( "magic "
                        <> show magic
                        <> ": refuses "
                        <> placeRole place
                        <> " on the other network, naming where it sits and both kinds"
                    )
                    $ do
                        let (bundle, tx) = versionOne magic [place]
                            other = otherNetwork (homeOf magic)
                        linesOf bundle
                            `shouldBe` [ transactionLine
                                            magic
                                            tx
                                            (placeAddress other place)
                                            (placeRole place)
                                            other
                                       ]
        forM_ magics $ \magic ->
            forM_ [minBound .. maxBound] $ \place ->
                it
                    ( "magic "
                        <> show magic
                        <> ": refuses a version 2 "
                        <> show place
                        <> " resolved from a producer that made it on the other network"
                    )
                    $ do
                        let (bundle, target, _, refs) = versionTwo magic [place]
                            other = otherNetwork (homeOf magic)
                            ref = head' [r | (p, r) <- refs, p == place]
                        linesOf bundle
                            `shouldBe` [ transactionLine
                                            magic
                                            target
                                            (refAddress other)
                                            (refRole place ref)
                                            other
                                       ]
        it "reports every address of the other network, each by itself" $ do
            let magic = 42
                moved = [OutputAt 1, CollateralReturnAt, WithdrawalAt]
                (bundle, tx) = versionOne magic moved
            linesOf bundle
                `shouldBe` sort
                    [ transactionLine
                        magic
                        tx
                        (placeAddress Mainnet p)
                        (placeRole p)
                        Mainnet
                    | p <- moved
                    ]
        it "reports every transaction of the bundle that has one" $ do
            let magic = mainnetMagic'
                (one, tx1) = versionOne magic [OutputAt 0]
                (two, tx2) = versionOne magic [NetworkFieldAt]
                bundle =
                    one
                        { bundleTransactions =
                            bundleTransactions one
                                <> bundleTransactions two
                        }
            identityOf tx1 `shouldNotBe` identityOf tx2
            linesOf bundle
                `shouldBe` sort
                    [ transactionLine
                        magic
                        tx1
                        (placeAddress Testnet (OutputAt 0))
                        (outputRole 0)
                        Testnet
                    , transactionLine
                        magic
                        tx2
                        (placeAddress Testnet NetworkFieldAt)
                        (placeRole NetworkFieldAt)
                        Testnet
                    ]
        it
            "refuses a Byron address, which names mainnet, under a test magic, and passes it under the mainnet magic"
            $ do
                let tx = byronTransaction
                case bundleRefusals (bundleOfTx 42 tx) of
                    [one] ->
                        renderBundleRefusal one
                            `shouldSatisfy` \rendered ->
                                ( "transaction-network: the transaction "
                                    <> hexOf (identityOf tx)
                                    <> " names "
                                )
                                    `isPrefixOf` rendered
                                    && ( " as output 0, which is mainnet, and the bundle declares network magic 42, a test network"
                                            `isInfixOf` rendered
                                       )
                    other -> expectationFailure ("refusals: " <> show other)
                linesOf (bundleOfTx mainnetMagic' tx) `shouldBe` []

        forM_ magics $ \magic ->
            it
                ( "magic "
                    <> show magic
                    <> ": an input that resolves is judged though another reference of the bundle does not"
                )
                $ do
                    let (bundle, target, resolving) = versionTwoPartlyBroken magic
                        home = homeOf magic
                        wanted =
                            transactionLine
                                magic
                                target
                                (refAddress (otherNetwork home))
                                (refRole SpendingRef resolving)
                                (otherNetwork home)
                    linesOf bundle `shouldSatisfy` elem wanted
                    linesOf bundle
                        `shouldSatisfy` any ("output-index:" `isPrefixOf`)

    describe "signer address" $ do
        forM_ magics $ \magic ->
            it
                ( "magic "
                    <> show magic
                    <> ": refuses a signer on the other network, naming it and both kinds"
                )
                $ do
                    let (bundle, _) = versionOne magic []
                        wrong = flippedSigner magic
                        other = otherNetwork (homeOf magic)
                        withWrong =
                            withSigners
                                (signerText (homeOf magic) :| [wrong])
                                bundle
                    linesOf withWrong
                        `shouldBe` [signerLine magic wrong other]
        it
            "reports a signer and a transaction on the other network separately"
            $ do
                let magic = 42
                    (bundle, tx) = versionOne magic [OutputAt 0]
                    wrong = flippedSigner magic
                    mixed = withSigners (wrong :| []) bundle
                linesOf mixed
                    `shouldBe` sort
                        [ transactionLine
                            magic
                            tx
                            (placeAddress Mainnet (OutputAt 0))
                            (outputRole 0)
                            Mainnet
                        , signerLine magic wrong Mainnet
                        ]
        forM_ magics $ \magic ->
            it
                ( "magic "
                    <> show magic
                    <> ": reports every signer of the other network, each by itself, and none of the others"
                )
                $ do
                    let (bundle, _) = versionOne magic []
                        home = homeOf magic
                        other = otherNetwork home
                        wrongs =
                            [ signerOf fixedKey other
                            , signerOf strangerKey other
                            , signerOf thirdKey other
                            ]
                        rights = [signerOf strangerKey home, signerOf thirdKey home]
                        signers = case wrongs of
                            w : ws -> w :| (rights <> ws)
                            [] -> error "no wrong signers"
                    linesOf (withSigners signers bundle)
                        `shouldBe` sort [signerLine magic w other | w <- wrongs]
        it
            "reports several signers and several transactions on the other network, every one separately"
            $ do
                let magic = 42
                    (one, tx1) = versionOne magic [OutputAt 0]
                    (two, tx2) = versionOne magic [CollateralReturnAt, NetworkFieldAt]
                    wrongs =
                        [signerOf fixedKey Mainnet, signerOf strangerKey Mainnet]
                    bundle =
                        withSigners
                            (signerOf thirdKey Testnet :| wrongs)
                            one
                                { bundleTransactions = bundleTransactions one <> bundleTransactions two
                                }
                identityOf tx1 `shouldNotBe` identityOf tx2
                linesOf bundle
                    `shouldBe` sort
                        ( [ transactionLine
                                magic
                                tx1
                                (placeAddress Mainnet (OutputAt 0))
                                (outputRole 0)
                                Mainnet
                          ]
                            <> [ transactionLine
                                magic
                                tx2
                                (placeAddress Mainnet p)
                                (placeRole p)
                                Mainnet
                               | p <- [CollateralReturnAt, NetworkFieldAt]
                               ]
                            <> [signerLine magic w Mainnet | w <- wrongs]
                        )

    describe "consistent bundle" $ do
        forM_ magics $ \magic -> do
            it
                ( "version 1 on magic "
                    <> show magic
                    <> " passes, and the same bundle with one address moved is refused"
                )
                $ do
                    let (bundle, _) = versionOne magic []
                        (moved, _) = versionOne magic [OutputAt 1]
                    linesOf bundle `shouldBe` []
                    linesOf moved `shouldSatisfy` (not . null)
                    forM_ (linesOf moved) $ \line ->
                        line `shouldSatisfy` ("transaction-network:" `isPrefixOf`)
            it
                ( "version 2 on magic "
                    <> show magic
                    <> " passes, and the same bundle with one resolved input moved is refused"
                )
                $ do
                    let (bundle, _, _, _) = versionTwo magic []
                        (moved, _, _, _) = versionTwo magic [SpendingRef]
                    linesOf bundle `shouldBe` []
                    linesOf moved `shouldSatisfy` (not . null)
            it
                ( "magic "
                    <> show magic
                    <> " passes with signers on its network, and refuses a signer moved"
                )
                $ do
                    let (bundle, _) = versionOne magic []
                    toList (bundleSigners bundle)
                        `shouldBe` [signerText (homeOf magic)]
                    linesOf bundle `shouldBe` []
                    linesOf (withSigners (flippedSigner magic :| []) bundle)
                        `shouldSatisfy` (not . null)
        it
            "a test magic other than the one the address was built for is no mismatch: the header tells mainnet from a test network only"
            $ do
                let (bundle, _) = versionOne 42 []
                linesOf bundle{bundleNetworkMagic = 1} `shouldBe` []
                linesOf bundle{bundleNetworkMagic = mainnetMagic'}
                    `shouldSatisfy` (not . null)

head' :: [a] -> a
head' = \case
    x : _ -> x
    [] -> error "NetworkGuardSpec: no reference at the place"
