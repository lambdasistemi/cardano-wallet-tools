{-# LANGUAGE DataKinds #-}
{-# LANGUAGE PatternSynonyms #-}

{- |
Module      : Cardano.Wallet.Tools.Ledger.SignViewFlowSpec
Description : Who the view says loses and who gains
License     : Apache-2.0

The first block of every transaction: the net flow by owner. Each figure
expected here is computed from what the spec built the transaction out
of, never read from the view under test, and the balance is checked by
adding the lines the view renders, not by reading its difference line.
-}
module Cardano.Wallet.Tools.Ledger.SignViewFlowSpec (spec) where

import Cardano.Crypto.Hash (hashFromBytes)
import Cardano.Ledger.Address (Addr)
import Cardano.Ledger.Api.Tx (bodyTxL)
import Cardano.Ledger.Api.Tx.AuxData (Metadatum (..))
import Cardano.Ledger.Api.Tx.Cert (pattern RegPoolTxCert)
import Cardano.Ledger.Api.Tx.Out (addrTxOutL)
import Cardano.Ledger.BaseTypes (StrictMaybe (..), textToUrl)
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Conway.Governance
    ( Anchor (..)
    , GovAction (..)
    , ProposalProcedure (..)
    )
import Cardano.Ledger.Conway.TxCert
    ( ConwayDelegCert (..)
    , ConwayGovCert (..)
    , ConwayTxCert (..)
    )
import Cardano.Ledger.Hashes (unsafeMakeSafeHash)
import Cardano.Ledger.TxIn (TxIn)
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , BundleTransaction (..)
    )
import Cardano.Wallet.Tools.Ledger.NetFlow (netFlow)
import Control.Monad (forM, forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (isInfixOf, isPrefixOf, nub, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text qualified as T
import Data.Word (Word8)
import Lens.Micro ((^.))
import Support.Ledger (ConwayTx)
import Support.Resolution (outRef, produces)
import Support.SignView
import Support.SignViewFlow
import Support.SignViewScripts
    ( accountOf
    , keyCredential
    , poolOf
    , poolRegistrationParams
    )
import Support.Vault (withTempDir)
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck

spec :: Spec
spec = describe "the signer's view opens with the net flow by owner" $ do
    placement
    owners
    amounts
    tokenNames
    feePayer
    ledgerLines
    unbalanced
    unresolved
    accountsForEverything

-- * Producers

usdm, plain, odd', labelled, otherPolicy :: Token
usdm = token 0xc4 (BS.pack [0x00, 0x14, 0xdf, 0x10] <> "USDM")
plain = token 0x0a "PLAIN"
odd' = token 0x0b (BS.pack [0x01, 0x02, 0x03])
-- a label whose check byte is wrong: the bytes are no printable name
labelled = token 0x0c (BS.pack [0x00, 0x14, 0xde, 0x10] <> "USDM")
otherPolicy = token 0x0d "PLAIN"

usdmName :: String
usdmName = tokenId usdm <> " \"USDM\""

-- | The fee payer's address, the address of no entity.
payer :: Word8
payer = 0x51

-- | The lines of the block of a world's view, without its header.
block :: World -> [String]
block = blockOn 42

blockOn :: Int -> World -> [String]
blockOn m = drop 1 . netBlock . worldView Nothing (fromIntegral m)

ownerLine :: Integer -> String -> String
ownerLine n name = "    " <> signedAdaFigure n <> " ADA  " <> name

tokenLine :: String -> Integer -> String
tokenLine named n = "      token " <> named <> ": " <> signedUnits n

bothLine :: String -> Integer -> Integer -> Integer -> String
bothLine named net spent' received =
    tokenLine named net <> both spent' received

sameLine :: String -> Integer -> String
sameLine named n =
    "      token " <> named <> ": no net change" <> both n n

both :: Integer -> Integer -> String
both s r =
    " (spends "
        <> grouped s
        <> " units, receives "
        <> grouped r
        <> " units)"

adaBoth :: Integer -> Integer -> String
adaBoth s r =
    "      ADA: spends " <> adaFigure s <> ", receives " <> adaFigure r

note :: String
note =
    "    token names are as the token writes them and units are raw:"
        <> " neither the name nor a decimal scale is verified"

-- | Every line of the block, in order: the world's one transaction.
shouldShow :: World -> [String] -> Expectation
shouldShow world expected = block world `shouldBe` expected

-- * net-flow-first

placement :: Spec
placement = describe "the block comes first" $ do
    it
        "each transaction of a bundle has the owners and amounts of its own"
        $ do
            let former =
                    emptyWorld
                        { spent = [paying (keyAt 1) 10_000_000 []]
                        , paid =
                            [ paying (keyAt 0x22) 4_000_000 []
                            , paying (keyAt 1) 5_800_000 []
                            ]
                        , fee = 200_000
                        }
                latter =
                    emptyWorld
                        { spent = [paying (keyAt 2) 20_000_000 []]
                        , paid =
                            [ paying (keyAt 0x33) 7_000_000 []
                            , paying (keyAt 2) 12_700_000 []
                            ]
                        , fee = 300_000
                        }
                ls =
                    bundleView Nothing $
                        v2Bundle
                            [worldTarget former, worldTarget latter]
                            (producersOf former <> producersOf latter)
                following =
                    [ next
                    | (l, next) <- zip ls (drop 1 ls)
                    , "transaction " `isPrefixOf` l
                    ]
            following `shouldBe` [flowStart, flowStart]
            netBlocks ls
                `shouldBe` [
                               [ flowStart
                               , ownerLine (-4_200_000) (spelled (keyAt 1))
                               , adaBoth 10_000_000 5_800_000
                               , ownerLine 4_000_000 (spelled (keyAt 0x22))
                               ]
                           ,
                               [ flowStart
                               , ownerLine (-7_300_000) (spelled (keyAt 2))
                               , adaBoth 20_000_000 12_700_000
                               , ownerLine 7_000_000 (spelled (keyAt 0x33))
                               ]
                           ]
    it "has its addresses spelled here as the view's rows spell them" $ do
        let paidTo = [keyAt 1, stakedAt 1 9, scriptAt 3, byronAt]
            world =
                emptyWorld
                    { spent = [paying (keyAt 1) 20_000_000 []]
                    , paid = [paying address 4_000_000 [] | address <- paidTo]
                    , withdrawn = [(0x61, 1)]
                    , fee = 200_000
                    }
            ls = worldView Nothing 42 world
            shows' start = ls `shouldSatisfy` any (isPrefixOf start)
        forM_ (zip [0 :: Int ..] paidTo) $ \(n, address) ->
            shows' ("  output " <> show n <> ": " <> spelled address <> " ")
        shows' ("    " <> stakeSpelled 0x61 <> " ")
    it "says nothing the bundle's builder wrote" $ do
        let world = simple 1
            honest = worldBundle 42 world
            lie = "pays 999999999 lovelace to the other side"
            claimed =
                honest
                    { bundleCommand = "claims 424242 ADA"
                    , bundleTransactions =
                        fmap
                            (\t -> t{bundleTxEffects = [T.pack lie]})
                            (bundleTransactions honest)
                    }
        netBlock (bundleView Nothing claimed)
            `shouldBe` netBlock (bundleView Nothing honest)
        netBlock (bundleView Nothing honest) `shouldSatisfy` (not . null)
    it "opens with the same lines when metadata claims other figures" $ do
        let tx = worldTarget (simple 1)
            claiming = withMetadata [(1694, claim)] tx
            claim = metadatumText "pays 424242 ADA to someone else"
            first t =
                takeWhile (not . isPrefixOf "  fee ") $
                    bundleView
                        Nothing
                        (v2Bundle [t] (producersOf (simple 1)))
            blind =
                map (\l -> if "transaction " `isPrefixOf` l then "transaction" else l)
        identityOfView tx `shouldNotBe` identityOfView claiming
        blind (first claiming) `shouldBe` blind (first tx)
        netBlock (first tx) `shouldSatisfy` (not . null)
  where
    identityOfView t =
        take 1 . filter (isPrefixOf "transaction ") $
            bundleView Nothing (v1Bundle [t])

-- | A world of one spender and one other owner, balanced.
simple :: Word8 -> World
simple seed =
    emptyWorld
        { spent = [paying (keyAt seed) 10_000_000 []]
        , paid =
            [ paying (keyAt 0x22) 4_000_000 []
            , paying (keyAt seed) 5_800_000 []
            ]
        , fee = 200_000
        }

producersOf :: World -> [ConwayTx]
producersOf world =
    [produces n [out] | (n, out) <- zip [1 ..] (spent world)]

metadatumText :: String -> Metadatum
metadatumText = S . T.pack

-- * one-line-per-owner

owners :: Spec
owners = describe "there is one line for each owner" $ do
    it "two addresses of one payment credential are one owner" $ do
        let world =
                emptyWorld
                    { spent =
                        [paying (stakedAt 1 9) 7_000_000 [], paying (keyAt 1) 2_000_000 []]
                    , paid = [paying (keyAt 2) 8_800_000 []]
                    , fee = 200_000
                    }
            first = firstAddress world
        shouldShow
            world
            [ ownerLine (-9_000_000) (spelled first <> " (2 addresses)")
            , ownerLine 8_800_000 (spelled (keyAt 2))
            ]
    it "a script and a key of the same bytes are two owners" $ do
        let world =
                emptyWorld
                    { spent = [paying (scriptAt 1) 5_000_000 []]
                    , paid = [paying (keyAt 1) 4_800_000 []]
                    , fee = 200_000
                    }
        block world
            `shouldMatchList` [ ownerLine (-5_000_000) (spelled (scriptAt 1))
                              , ownerLine 4_800_000 (spelled (keyAt 1))
                              ]
    it "a Byron address is its own owner, spelled as a row spells it" $ do
        let world =
                emptyWorld
                    { spent = [paying byronAt 3_000_000 []]
                    , paid = [paying (keyAt 2) 2_800_000 []]
                    , fee = 200_000
                    }
        shouldShow
            world
            [ ownerLine (-3_000_000) (spelled byronAt)
            , ownerLine 2_800_000 (spelled (keyAt 2))
            ]
    it
        "orders owners by first appearance: inputs, then withdrawals, then outputs"
        $ do
            let spends = [paying (keyAt n) 4_000_000 [] | n <- [1, 2, 3]]
                world =
                    emptyWorld
                        { spent = spends
                        , paid =
                            [ paying (keyAt 7) 3_000_000 []
                            , paying (keyAt 3) 1_000_000 []
                            , paying (keyAt 8) 8_300_000 []
                            ]
                        , withdrawn = [(0x61, 500_000)]
                        , fee = 200_000
                        }
                refsInOrder =
                    map fst . sortOn snd $
                        [ (addr, outRef p 0 :: TxIn)
                        | (p, addr) <- zip (producersOf world) (map (^. addrTxOutL) spends)
                        ]
                names =
                    [ l
                    | l <- block world
                    , not ("      " `isPrefixOf` l)
                    ]
                expectedOrder =
                    map spelled refsInOrder
                        <> ["rewards of " <> stakeSpelled 0x61]
                        <> map spelled [keyAt 7, keyAt 8]
            map (drop 1 . dropWhile (/= ' ') . drop 4) names
                `shouldSatisfy` \shown ->
                    length shown == length expectedOrder
                        && and [o `isInfixOf` s | (o, s) <- zip expectedOrder shown]
    it
        "names an owner by the overlay's labels, a stake account by the stake label"
        $ withTempDir "names"
        $ \dir -> do
            package <-
                namingPackage
                    dir
                    [ Declared "Script Till" PaymentScript (credentialSeed 1) Nothing
                    , Declared "Staker" StakeKey (credentialSeed 0x61) Nothing
                    ]
            let world =
                    emptyWorld
                        { spent = [paying (scriptAt 1) 6_000_000 []]
                        , paid = [paying (keyAt 2) 6_300_000 []]
                        , withdrawn = [(0x61, 500_000)]
                        , fee = 200_000
                        }
                shown = drop 1 (netBlock (worldView (Just package) 42 world))
            shown
                `shouldBe` [ ownerLine (-6_000_000) "Script Till"
                           , ownerLine (-500_000) "rewards of Staker"
                           , ownerLine 6_300_000 (spelled (keyAt 2))
                           ]

firstOf :: [a] -> a
firstOf = \case
    x : _ -> x
    [] -> error "SignViewFlowSpec: nothing to take the first of"

-- | The address of the first spent output in the ledger's input order.
firstAddress :: World -> Addr
firstAddress world =
    firstOf
        [ a
        | (_, a) <-
            sortOn
                fst
                [ (outRef p 0 :: TxIn, o ^. addrTxOutL)
                | (p, o) <- zip (producersOf world) (spent world)
                ]
        ]

credentialSeed :: Word8 -> ByteString
credentialSeed = BS.replicate 28

-- * owner-amounts

amounts :: Spec
amounts = describe "an owner's amounts" $ do
    it
        "are signed ADA with separated thousands, and both amounts when it spends and receives"
        $ do
            let world =
                    emptyWorld
                        { spent = [paying (keyAt 1) 1_234_567_890_123 []]
                        , paid =
                            [ paying (keyAt 2) 1_000_000_000_000 []
                            , paying (keyAt 1) 234_567_690_123 []
                            ]
                        , fee = 200_000
                        }
            shouldShow
                world
                [ ownerLine (-1_000_000_200_000) (spelled (keyAt 1))
                , adaBoth 1_234_567_890_123 234_567_690_123
                , ownerLine 1_000_000_000_000 (spelled (keyAt 2))
                ]
    it "say no net change in ADA when the owner neither gains nor loses" $ do
        let world =
                emptyWorld
                    { spent =
                        [ paying (keyAt 1) 3_000_000 []
                        , paying (keyAt payer) 2_000_000 []
                        ]
                    , paid =
                        [ paying (keyAt 1) 3_000_000 []
                        , paying (keyAt payer) 1_800_000 []
                        ]
                    , fee = 200_000
                    }
        block world
            `shouldContain` [ "    no net change in ADA  " <> spelled (keyAt 1)
                            , adaBoth 3_000_000 3_000_000
                            ]
    it
        "give each token one line: signed, or no net change, with both amounts when it spends and receives"
        $ do
            let world =
                    emptyWorld
                        { spent =
                            [ paying
                                (keyAt 1)
                                5_000_000
                                [(usdm, 23_500_000_000), (plain, 10), (odd', 4)]
                            ]
                        , paid =
                            [ paying (keyAt 2) 2_000_000 [(usdm, 18_750_000_000), (odd', 4)]
                            , paying (keyAt 1) 2_800_000 [(usdm, 4_750_000_000), (plain, 10)]
                            ]
                        , fee = 200_000
                        }
            shouldShow
                world
                [ ownerLine (-2_200_000) (spelled (keyAt 1))
                , adaBoth 5_000_000 2_800_000
                , sameLine (tokenId plain <> " \"PLAIN\"") 10
                , tokenLine (tokenId odd') (-4)
                , bothLine usdmName (-18_750_000_000) 23_500_000_000 4_750_000_000
                , ownerLine 2_000_000 (spelled (keyAt 2))
                , tokenLine (tokenId odd') 4
                , tokenLine usdmName 18_750_000_000
                , note
                ]

-- * token names

tokenNames :: Spec
tokenNames = describe "a token is named by its whole asset id" $ do
    let shown t =
            [ l
            | l <- block world
            , "      token " `isPrefixOf` l
            ]
          where
            world =
                emptyWorld
                    { spent = [paying (keyAt 1) 3_000_000 [(t, 7)]]
                    , paid = [paying (keyAt 2) 2_800_000 [(t, 7)]]
                    , fee = 200_000
                    }
        lineFor named = [tokenLine named (-7), tokenLine named 7]
    it
        "with a printable name in quotes, after a valid CIP-67 label that is not shown"
        $ do
            shown usdm `shouldBe` lineFor usdmName
            shown (token 1 (BS.pack [0x00, 0x0d, 0xe1, 0x40] <> "NFT"))
                `shouldBe` lineFor
                    ( tokenId (token 1 (BS.pack [0x00, 0x0d, 0xe1, 0x40] <> "NFT"))
                        <> " \"NFT\""
                    )
    it
        "with no name when the label is not valid or a byte is not printable ASCII"
        $ do
            shown labelled `shouldBe` lineFor (tokenId labelled)
            shown odd' `shouldBe` lineFor (tokenId odd')
            shown (token 2 "caf\195\169")
                `shouldBe` lineFor (tokenId (token 2 "caf\195\169"))
            shown (token 3 "") `shouldBe` lineFor (tokenId (token 3 ""))
    it "whose quotes and backslashes cannot end the name early" $
        shown (token 4 "a\": +9 units (\\")
            `shouldBe` lineFor
                ( tokenId (token 4 "a\": +9 units (\\")
                    <> " \"a\\\": +9 units (\\\\\""
                )
    it "keeps two policies with one name apart" $ do
        let world =
                emptyWorld
                    { spent = [paying (keyAt 1) 3_000_000 [(plain, 7), (otherPolicy, 3)]]
                    , paid = [paying (keyAt 2) 2_800_000 [(plain, 7), (otherPolicy, 3)]]
                    , fee = 200_000
                    }
        block world
            `shouldContain` [ tokenLine (tokenId plain <> " \"PLAIN\"") 7
                            , tokenLine (tokenId otherPolicy <> " \"PLAIN\"") 3
                            ]

-- * fee-payer

feePayer :: Spec
feePayer = describe "the fee payer" $ do
    let marked world =
            [l | l <- block world, "(fee payer)" `isInfixOf` l]
    it
        "is the one owner whose net ADA is exactly minus the fee, and comes last"
        $ do
            let world =
                    emptyWorld
                        { spent =
                            [ paying (keyAt payer) 2_000_000 []
                            , paying (keyAt 1) 9_000_000 []
                            ]
                        , paid =
                            [ paying (keyAt payer) 1_800_000 []
                            , paying (keyAt 2) 9_000_000 []
                            ]
                        , fee = 200_000
                        }
            marked world
                `shouldBe` [ownerLine (-200_000) (spelled (keyAt payer) <> " (fee payer)")]
            dropWhile (/= firstOf (marked world)) (block world)
                `shouldBe` [ firstOf (marked world)
                           , adaBoth 2_000_000 1_800_000
                           ]
    it "is not marked when two owners each pay exactly the fee" $ do
        let world =
                emptyWorld
                    { spent =
                        [ paying (keyAt 1) 2_000_000 []
                        , paying (keyAt 3) 2_000_000 []
                        ]
                    , paid =
                        [ paying (keyAt 1) 1_800_000 []
                        , paying (keyAt 3) 1_800_000 []
                        ]
                    , fee = 200_000
                    , donation = 200_000
                    }
        block world `shouldSatisfy` (not . null)
        marked world `shouldBe` []
    it "is not marked when the owner's tokens change" $ do
        let world =
                emptyWorld
                    { spent = [paying (keyAt 1) 2_000_000 [(plain, 3)]]
                    , paid =
                        [ paying (keyAt 1) 1_800_000 [(plain, 2)]
                        , paying (keyAt 2) 0 [(plain, 1)]
                        ]
                    , fee = 200_000
                    }
        block world `shouldSatisfy` (not . null)
        marked world `shouldBe` []
    it "can be a reward account that withdraws exactly the fee" $ do
        let world =
                emptyWorld
                    { spent = [paying (keyAt 1) 5_000_000 []]
                    , paid = [paying (keyAt 2) 5_000_000 []]
                    , withdrawn = [(0x61, 200_000)]
                    , fee = 200_000
                    }
        marked world
            `shouldBe` [ ownerLine
                            (-200_000)
                            ("rewards of " <> stakeSpelled 0x61 <> " (fee payer)")
                       ]

-- * flow-accounts-for-everything

registration
    , deregistration
        :: StrictMaybe Coin -> ConwayTxCert ConwayEra
registration = ConwayTxCertDeleg . ConwayRegCert (keyCredential 0x71)
deregistration = ConwayTxCertDeleg . ConwayUnRegCert (keyCredential 0x72)

drepRegistration :: Integer -> ConwayTxCert ConwayEra
drepRegistration d =
    ConwayTxCertGov (ConwayRegDRep (keyCredential 0x73) (Coin d) SNothing)

drepRetirement :: Integer -> ConwayTxCert ConwayEra
drepRetirement d =
    ConwayTxCertGov (ConwayUnRegDRep (keyCredential 0x74) (Coin d))

proposal :: Integer -> ProposalProcedure ConwayEra
proposal deposit =
    ProposalProcedure
        { pProcDeposit = Coin deposit
        , pProcReturnAddr = accountOf (keyCredential 0x75)
        , pProcGovAction = InfoAction
        , pProcAnchor =
            Anchor
                (must "url" (textToUrl 64 "https://example.test/a"))
                ( unsafeMakeSafeHash
                    (must "hash" (hashFromBytes (BS.replicate 32 0x76)))
                )
        }

ledgerLines :: Spec
ledgerLines = describe "what else moves value has its own line" $ do
    it
        "withdrawals are reward-account owners, and a withdrawal of zero has none"
        $ do
            let world =
                    emptyWorld
                        { spent = [paying (keyAt 1) 5_000_000 []]
                        , paid = [paying (keyAt 2) 8_300_000 []]
                        , withdrawn = [(0x61, 3_500_000), (0x62, 0)]
                        , fee = 200_000
                        }
            shouldShow
                world
                [ ownerLine (-5_000_000) (spelled (keyAt 1))
                , ownerLine (-3_500_000) ("rewards of " <> stakeSpelled 0x61)
                , ownerLine 8_300_000 (spelled (keyAt 2))
                ]
    it "deposits and refunds the body states are lines of the ledger's" $ do
        let world =
                emptyWorld
                    { spent = [paying (keyAt 1) 700_000_000 []]
                    , paid = [paying (keyAt 2) 97_800_000 []]
                    , proposals = [proposal 100_000_000]
                    , certificates =
                        [ registration (SJust (Coin 2_000_000))
                        , drepRegistration 500_000_000
                        , deregistration (SJust (Coin 3_000_000))
                        , drepRetirement 4_000_000
                        ]
                    , fee = 200_000
                    , donation = 7_000_000
                    }
        shouldShow
            world
            [ ownerLine (-700_000_000) (spelled (keyAt 1))
            , ownerLine 97_800_000 (spelled (keyAt 2))
            , "    "
                <> signedAdaFigure 602_000_000
                <> " ADA  deposits held by the ledger"
            , "    "
                <> signedAdaFigure (-7_000_000)
                <> " ADA  deposits returned by the ledger"
            ]
    it "mint and burn have a line for each token" $ do
        let world =
                emptyWorld
                    { spent = [paying (keyAt 1) 5_000_000 [(plain, 9)]]
                    , paid = [paying (keyAt 2) 4_800_000 [(usdm, 100), (plain, 4)]]
                    , minted = [(usdm, 100), (plain, -5)]
                    , fee = 200_000
                    }
        shouldShow
            world
            [ ownerLine (-5_000_000) (spelled (keyAt 1))
            , tokenLine (tokenId plain <> " \"PLAIN\"") (-9)
            , ownerLine 4_800_000 (spelled (keyAt 2))
            , tokenLine (tokenId plain <> " \"PLAIN\"") 4
            , tokenLine usdmName 100
            , "    burned token "
                <> tokenId plain
                <> " \"PLAIN\": "
                <> signedUnits (-5)
            , "    minted token " <> usdmName <> ": " <> signedUnits 100
            , note
            ]
    it "has no token note when no token moves" $ do
        block (simple 1) `shouldSatisfy` (not . null)
        block (simple 1) `shouldSatisfy` (note `notElem`)

-- * unbalanced-is-said

unbalanced :: Spec
unbalanced = describe "a transaction that does not add up says so" $ do
    let short certs =
            emptyWorld
                { spent = [paying (keyAt 1) 10_000_000 []]
                , paid = [paying (keyAt 2) 7_800_000 []]
                , fee = 200_000
                , certificates = certs
                }
        difference lovelace =
            "    "
                <> signedAdaFigure lovelace
                <> " ADA  deposits or refunds the transaction does not state"
        refused lovelace =
            "    does not balance: "
                <> signedAdaFigure lovelace
                <> " ADA unaccounted, the ledger would refuse it"
    forM_
        [ ("a registration with no deposit", [registration SNothing], 2_000_000)
        ,
            ( "a deregistration with no refund"
            , [deregistration SNothing]
            , 2_000_000
            )
        ,
            ( "a pool registration"
            , [RegPoolTxCert (poolRegistrationParams (poolOf 0x18))]
            , 2_000_000
            )
        ]
        $ \(what, certs, missing) ->
            it ("as deposits or refunds not stated, with " <> what) $ do
                let shown = block (short certs)
                shown `shouldContain` [difference missing]
                shown `shouldSatisfy` (not . any ("does not balance" `isInfixOf`))
                shown `shouldContain` [ownerLine (-10_000_000) (spelled (keyAt 1))]
    it "as does not balance otherwise" $ do
        let shown = block (short [])
        shown `shouldContain` [refused 2_000_000]
        shown `shouldSatisfy` (not . any ("does not state" `isInfixOf`))
    it "as does not balance, with a certificate that states its deposit" $ do
        let shown = block (short [registration (SJust (Coin 1_000_000))])
        shown `shouldContain` [refused 1_000_000]
    it "says money that appears from nowhere with a minus sign" $
        block (short []){paid = [paying (keyAt 2) 11_800_000 []]}
            `shouldContain` [refused (-2_000_000)]
    it
        "says the same of a token that does not sum to its mint, certificate or not"
        $ do
            let world certs =
                    (short certs)
                        { spent = [paying (keyAt 1) 10_000_000 [(plain, 5)]]
                        , paid = [paying (keyAt 2) 9_800_000 [(plain, 8)]]
                        }
                expected =
                    "    does not balance: "
                        <> signedUnits (-3)
                        <> " of token "
                        <> tokenId plain
                        <> " \"PLAIN\" unaccounted, the ledger would refuse it"
            block (world []) `shouldContain` [expected]
            block (world [registration SNothing]) `shouldContain` [expected]
    it "says nothing of the kind when it adds up" $ do
        block (simple 1) `shouldSatisfy` (not . null)
        concat (block (simple 1))
            `shouldSatisfy` (\s -> not ("does not" `isInfixOf` s))

-- * no-partial-flow

unresolved :: Spec
unresolved = describe "with a spending input the bundle does not resolve" $ do
    let line =
            flowStart
                <> " cannot be computed, the bundle does not carry the outputs this transaction spends"
        world = simple 1
        inputless =
            emptyWorld
                { paid = [paying (keyAt 3) 7_800_000 []]
                , fee = 200_000
                }
    it "shows one line in a version 1 bundle and no amount as a net" $ do
        let ls = netBlock (viewOf [worldTarget world])
        ls `shouldBe` [line]
    -- nothing to look up is not a flow that is known: the bundle carries
    -- no resolution at all
    it "shows it in a version 1 bundle for a transaction with no input" $ do
        netBlock (viewOf [worldTarget inputless]) `shouldBe` [line]
    it "shows the flow of such a transaction in a version 2 bundle" $
        netBlock (worldView Nothing 42 inputless)
            `shouldBe` [ flowStart
                       , ownerLine 7_800_000 (spelled (keyAt 3))
                       , "    does not balance: -8.000000 ADA unaccounted, the ledger would refuse it"
                       ]
    it "shows the same one line when one of two inputs has no producer" $ do
        let two =
                emptyWorld
                    { spent = [paying (keyAt 1) 4_000_000 [], paying (keyAt 2) 4_000_000 []]
                    , paid = [paying (keyAt 3) 7_800_000 []]
                    , fee = 200_000
                    }
            bundle = v2Bundle [worldTarget two] (take 1 (producersOf two))
        netBlock (bundleView Nothing bundle) `shouldBe` [line]
    it
        "gives no flow from a map that has one spending input and lacks another"
        $ do
            let two =
                    emptyWorld
                        { spent = [paying (keyAt 1) 4_000_000 [], paying (keyAt 2) 4_000_000 []]
                        , paid = [paying (keyAt 3) 7_800_000 []]
                        , fee = 200_000
                        }
                resolved =
                    Map.fromList
                        [ (outRef p 0, out)
                        | (p, out) <- zip (producersOf two) (spent two)
                        ]
                body = worldTarget two ^. bodyTxL
            netFlow resolved body `shouldSatisfy` isJust
            netFlow (Map.deleteMin resolved) body `shouldBe` Nothing
            netFlow (Map.deleteMax resolved) body `shouldBe` Nothing

-- * the balance of the rendered lines

data Movement = Movement
    { movedWorld :: World
    , movedOwners :: [(String, Integer, [(Token, Integer)])]
    -- ^ the net of each owner, computed here from what it spends and receives
    }

instance Show Movement where
    show m =
        show
            ( fee (movedWorld m)
            , donation (movedWorld m)
            , movedOwners m
            )

genTokens :: [Token]
genTokens = [usdm, plain, odd', otherPolicy]

-- | The addresses that are one owner with the address of 'keyAt' 1.
ownerOf :: Addr -> Addr
ownerOf address
    | address == stakedAt 1 9 = keyAt 1
    | otherwise = address

{- | A balanced transaction: owners under one or two addresses, tokens,
withdrawals, mint and burn, donation, stated deposits and refunds. The
outputs are what is left, cut in as many pieces as there are outputs.
-}
genMovement :: Gen Movement
genMovement = do
    let addresses =
            [keyAt 1, stakedAt 1 9, keyAt 2, scriptAt 3, byronAt, keyAt 4]
    inputs <- resize 5 . listOf1 $ do
        address <- elements addresses
        lovelace <- choose (2_000_000, 900_000_000_000)
        held <- sublistOf genTokens
        holding <- mapM (\t -> (,) t <$> choose (1, 1_000_000_000)) held
        pure (address, lovelace, holding)
    withdrawals <-
        sublistOf [0x61, 0x62]
            >>= mapM (\s -> (,) s <$> choose (0, 50_000_000))
    stated <- sublistOf [2_000_000, 500_000_000]
    refunds <- sublistOf [1_000_000, 3_000_000]
    donated <- elements [0, 7_000_000]
    paidFee <- choose (150_000, 400_000)
    burned <- sublistOf (nub [t | (_, _, ts) <- inputs, (t, _) <- ts])
    burnedBy <- forM burned $ \t -> do
        let held = sum [n | (_, _, ts) <- inputs, (t', n) <- ts, t' == t]
        (,) t . negate <$> choose (1, held)
    added <- sublistOf [usdm, labelled]
    addedBy <- mapM (\t -> (,) t <$> choose (1, 5000)) added
    targets <- resize 4 (listOf1 (elements addresses))
    let available =
            sum [l | (_, l, _) <- inputs]
                + sum (map snd withdrawals)
                + sum refunds
                - sum stated
                - donated
                - paidFee
        moved = burnedBy <> addedBy
        tokenTotals =
            Map.filter
                (/= 0)
                ( Map.fromListWith
                    (+)
                    ([(t, n) | (_, _, ts) <- inputs, (t, n) <- ts] <> moved)
                )
    if available < 0
        then genMovement
        else do
            shares <- split available (length targets)
            columns <- forM (Map.toList tokenTotals) $ \(t, whole) ->
                map (t,) <$> split whole (length targets)
            let held i = [pair | column <- columns, let pair = column !! i, snd pair > 0]
                received = zip3 targets shares (map held [0 ..])
                certs =
                    [registration (SJust (Coin d)) | d <- take 1 stated]
                        <> [drepRegistration d | d <- drop 1 stated]
                        <> [deregistration (SJust (Coin r)) | r <- take 1 refunds]
                        <> [drepRetirement r | r <- drop 1 refunds]
                world =
                    emptyWorld
                        { spent = [paying a l ts | (a, l, ts) <- inputs]
                        , paid = [paying a l ts | (a, l, ts) <- received]
                        , fee = paidFee
                        , donation = donated
                        , withdrawn = withdrawals
                        , certificates = certs
                        , minted = moved
                        }
                flows =
                    Map.fromListWith
                        add
                        ( [ (spelled (ownerOf a), (negate l, tokensTimes (-1) ts))
                          | (a, l, ts) <- inputs
                          ]
                            <> [ (spelled (ownerOf a), (l, tokensTimes 1 ts))
                               | (a, l, ts) <- received
                               ]
                        )
                add (l, ts) (l', ts') = (l + l', Map.unionWith (+) ts ts')
                tokensTimes k ts =
                    Map.fromListWith (+) [(t, k * n) | (t, n) <- ts]
                expected =
                    [ (name, l, Map.toList (Map.filter (/= 0) ts))
                    | (name, (l, ts)) <- Map.toList flows
                    ]
                        <> [ ("rewards of " <> stakeSpelled s, negate n, [])
                           | (s, n) <- withdrawals
                           , n /= 0
                           ]
            pure (Movement world expected)
  where
    split whole n = do
        cuts <- vectorOf (n - 1) (choose (0, whole))
        let ordered = sortOn id cuts
        pure (zipWith (-) (ordered <> [whole]) (0 : ordered))

-- | The figures of the block of a world's view.
figuresOf :: World -> [Figure]
figuresOf = readFigures . netBlock . worldView Nothing 42

-- | The rendered figures with one line's amount altered by one lovelace.
alterOne :: [Figure] -> [Figure]
alterOne = \case
    [] -> []
    AdaLine name n : rest -> AdaLine name (n + 1) : rest
    other : rest -> other : alterOne rest

-- | Whether the figures of a world's block add up, by the lines alone.
addsUp :: World -> [Figure] -> Bool
addsUp world =
    balances
        (fee world)
        (donation world)
        [(tokenId t, n) | (t, n) <- minted world]

{- | The owner a rendered name is: the name without what follows it in
parentheses, the second address of an owner read as its first.
-}
ownerNamed :: String -> String
ownerNamed name
    | bare == spelled (stakedAt 1 9) = spelled (keyAt 1)
    | otherwise = bare
  where
    bare = untilParenthesis name
    untilParenthesis s = case s of
        [] -> []
        c : cs
            | " (" `isPrefixOf` s -> []
            | otherwise -> c : untilParenthesis cs

accountsForEverything :: Spec
accountsForEverything = describe "the rendered lines account for everything" $
    modifyMaxSuccess (const 200) $ do
        prop
            "the ADA of the lines sums to minus fee and donation and each token to its mint"
            $ forAll genMovement
            $ \m ->
                let world = movedWorld m
                    figures = figuresOf world
                in  counterexample (unlines (worldView Nothing 42 world)) $
                        conjoin
                            [ counterexample "no figures" (not (null figures))
                            , counterexample "they do not add up" (addsUp world figures)
                            , counterexample "an altered figure still adds up" $
                                not (addsUp world (alterOne figures))
                            ]
        prop "each owner's line carries that owner's own net" $
            forAll genMovement $ \m ->
                let world = movedWorld m
                    figures = figuresOf world
                    shownAda =
                        Map.fromList
                            [(ownerNamed name, n) | AdaLine name n <- figures]
                    shownTokens =
                        Map.fromListWith
                            (+)
                            [ ((ownerNamed o, t), n)
                            | TokenLine o t n <- figures
                            , n /= 0
                            ]
                    wantedTokens =
                        Map.fromList
                            [ ((name, tokenId t), n)
                            | (name, _, ts) <- movedOwners m
                            , (t, n) <- ts
                            ]
                in  counterexample (unlines (worldView Nothing 42 world)) $
                        conjoin
                            [ conjoin
                                [ counterexample name (Map.lookup name shownAda === Just l)
                                | (name, l, _) <- movedOwners m
                                ]
                            , shownTokens === wantedTokens
                            ]
