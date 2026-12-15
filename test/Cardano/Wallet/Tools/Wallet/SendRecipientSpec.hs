{- |
Module      : Cardano.Wallet.Tools.Wallet.SendRecipientSpec
Description : How a person writes a recipient of send, and what is refused
License     : Apache-2.0

A recipient is one @--to@: an address, an amount of ada with up to six
decimals or of lovelace, and any tokens, each as @+ QUANTITY
POLICY.NAME@ with the policy and the name in hex, the notation of
@cardano-cli@. What is written is read before the chain is touched, and
what cannot be read is refused with the status of @send@, naming the
text that was refused, with nothing read from the chain and nothing sent.
-}
module Cardano.Wallet.Tools.Wallet.SendRecipientSpec (spec) where

import Cardano.Ledger.Api.Tx.Out (addrTxOutL)
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Mary.Value
    ( AssetName (..)
    , MaryValue (..)
    , MultiAsset (..)
    )
import Control.Monad (forM_)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Lens.Micro ((^.))
import Support.Ledger (scriptOutput)
import Support.Payment (maryValue, payee, renderAddress, tokenKey)
import Support.Send
import System.Exit (ExitCode (..))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SendRecipient: the recipient of a send"
        $ do
            accepted
            refused
            lookalikes

address :: String
address = T.unpack (renderAddress payee)

-- the same payment, however the person spells the recipient
accepted :: Spec
accepted =
    describe "spellings that mean one payment" $ do
        let policyHex = takeWhile (/= '.') (assetText (0, 0))
            nameHex = drop 1 (dropWhile (/= '.') (assetText (0, 0)))
        forM_
            [ ("whole ada", address <> " 5 ada", ask payee 5000000 [])
            , ("ada with decimals", address <> " 5.25 ada", ask payee 5250000 [])
            ,
                ( "ada with the six decimals there are"
                , address <> " 0.999999 ada"
                , ask payee 999999 []
                )
            , ("lovelace", address <> " 5250000 lovelace", ask payee 5250000 [])
            ,
                ( "more spaces than needed"
                , "  " <> address <> "   5   ada  "
                , ask payee 5000000 []
                )
            ,
                ( "a token, the policy and the name"
                , address <> " 5 ada + 4 " <> policyHex <> "." <> nameHex
                , ask payee 5000000 [((0, 0), 4)]
                )
            ,
                ( "two tokens"
                , address
                    <> " 5 ada + 4 "
                    <> assetText (0, 0)
                    <> " + 3 "
                    <> assetText (1, 1)
                , ask payee 5000000 [((0, 0), 4), ((1, 1), 3)]
                )
            ]
            $ \(label, text, wanted) ->
                it ("reads " <> label) $
                    withWorld defaultHoldings id $ \world -> do
                        expected <- expectedBody (worldHoldings world) [wanted]
                        (code, _, err) <- runTree world (sendLine world [text] ["--yes"])
                        (code, err) `shouldBe` (ExitSuccess, err)
                        sentTransactions world `shouldReturn` [expected]
        forM_
            [ ("without a dot", policyHex)
            , ("with a dot and nothing after", policyHex <> ".")
            ]
            $ \(how, spelling) ->
                it ("reads a policy with no asset name, " <> how) $
                    withWorld emptyNamed id $ \world -> do
                        let policy = case tokenKey (0, 0) of (p, _) -> p
                            value =
                                MaryValue
                                    (Coin 5000000)
                                    ( MultiAsset
                                        (Map.singleton policy (Map.singleton (AssetName mempty) 2))
                                    )
                            wanted = Ask payee value
                        expected <- expectedBody (worldHoldings world) [wanted]
                        (code, _, err) <-
                            runTree
                                world
                                ( sendLine
                                    world
                                    [address <> " 5 ada + 2 " <> spelling]
                                    ["--yes"]
                                )
                        (code, err) `shouldBe` (ExitSuccess, err)
                        sentTransactions world `shouldReturn` [expected]
  where
    emptyNamed =
        [ maryValue 100000000 []
        , MaryValue
            (Coin 50000000)
            ( MultiAsset
                ( Map.singleton
                    (case tokenKey (0, 0) of (p, _) -> p)
                    (Map.singleton (AssetName mempty) 5)
                )
            )
        ]

-- each refused with status 27, naming the text, before anything is read
refused :: Spec
refused =
    describe "what cannot be read is refused before the chain is touched" $
        forM_ cases $ \(label, text) ->
            it ("refuses " <> label) $
                withWorld defaultHoldings id $ \world -> do
                    (code, out, err) <-
                        runTree world (sendLine world [text] ["--yes"])
                    code `shouldBe` ExitFailure 27
                    out `shouldBe` ""
                    err `shouldSatisfy` isInfixOf ("recipient " <> show text)
                    eventsOf world `shouldReturn` []
                    submissions world `shouldReturn` []
  where
    scriptAddress =
        T.unpack (renderAddress (scriptOutput 7 ^. addrTxOutL))
    cases =
        [ ("an empty recipient", "")
        , ("an address with no amount", address)
        , ("an amount with no unit", address <> " 5")
        , ("a unit that is not ada or lovelace", address <> " 5 eth")
        , ("more than six decimals of ada", address <> " 0.1234567 ada")
        , ("decimals of lovelace", address <> " 5.5 lovelace")
        , ("a negative amount", address <> " -5 ada")
        , ("an amount that is not a number", address <> " five ada")
        , ("nothing to send", address <> " 0 ada")
        , ("text that is not an address", "not-an-address 5 ada")
        , ("an address of a script", scriptAddress <> " 5 ada")
        ,
            ( "a token without its plus"
            , address <> " 5 ada 4 " <> assetText (0, 0)
            )
        , ("a plus with no token", address <> " 5 ada +")
        ,
            ( "a quantity of nothing"
            , address <> " 5 ada + 0 " <> assetText (0, 0)
            )
        ,
            ( "a quantity that is not a number"
            , address <> " 5 ada + many " <> assetText (0, 0)
            )
        , ("a policy that is too short", address <> " 5 ada + 4 abcd.746f6b")
        ,
            ( "an asset name that is not hex"
            , address
                <> " 5 ada + 4 "
                <> takeWhile (/= '.') (assetText (0, 0))
                <> ".zz"
            )
        ,
            ( "an asset name of more than 32 bytes"
            , address
                <> " 5 ada + 4 "
                <> takeWhile (/= '.') (assetText (0, 0))
                <> "."
                <> replicate 66 'a'
            )
        ]

{- | Text that is not hex never selects a token: a letter of another script
whose low byte is a hex digit, put in place of any one hex digit of the
policy or of the name, is refused, and the refusal comes before the chain
is touched. The wallet holds the token the unmodified text names, so a
refusal is the only way the text is not paid.
-}
lookalikes :: Spec
lookalikes =
    describe "text that is not hex never selects a token"
        $ it
            "refuses a letter of another script in the place of any hex digit of a policy or a name"
        $ withWorld defaultHoldings id
        $ \world -> do
            let (policyHex, nameHex) =
                    case break (== '.') (assetText (0, 0)) of
                        (p, rest) -> (p, drop 1 rest)
                spellings =
                    [ replaceAt i c policyHex <> "." <> nameHex
                    | i <- [0 .. length policyHex - 1]
                    , c <- others
                    ]
                        <> [ policyHex <> "." <> replaceAt i c nameHex
                           | i <- [0 .. length nameHex - 1]
                           , c <- others
                           ]
            length spellings
                `shouldBe` length others * (length policyHex + length nameHex)
            forM_ spellings $ \spelling -> do
                let text = address <> " 5 ada + 1 " <> spelling
                (code, out, err) <-
                    runTree world (sendLine world [text] ["--yes"])
                (code, out) `shouldBe` (ExitFailure 27, "")
                err `shouldSatisfy` isInfixOf ("recipient " <> show text)
            eventsOf world `shouldReturn` []
            submissions world `shouldReturn` []
  where
    -- letters whose low byte is the code of 6, a, A and 0
    others = ['\x136', '\x161', '\xff41', '\x230']
    replaceAt i c text = take i text <> [c] <> drop (i + 1) text
