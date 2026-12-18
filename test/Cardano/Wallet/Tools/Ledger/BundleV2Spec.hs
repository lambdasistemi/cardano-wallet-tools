{- |
Module      : Cardano.Wallet.Tools.Ledger.BundleV2Spec
Description : The codec of bundle version 2: producers, and version 1 unchanged
License     : Apache-2.0

The version a bundle is written in follows from its producers: none,
version 1; a list, even an empty one, version 2. What the codec writes
it reads back, for both, and a version 1 file is read as it always was.
The transactions are built with the ledger and the JSON is changed with
the same helper the version 1 specs use, so nothing expected is typed
beside an assertion.
-}
module Cardano.Wallet.Tools.Ledger.BundleV2Spec (spec) where

import Cardano.Wallet.Tools.Ledger.Bundle
import Data.Aeson (Value (..), eitherDecodeStrict, toJSON)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.List (isPrefixOf)
import Support.Ledger
import Test.Hspec
import Test.QuickCheck
    ( Gen
    , choose
    , forAll
    , frequency
    , property
    , vectorOf
    , (===)
    )

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Ledger.BundleV2: producers in the codec"
        $ do
            writing
            reading
            roundTrip

-- | A producer of the transaction with that bound, honestly recorded.
producerOf :: Int -> Producer
producerOf bound =
    Producer
        { producerIdentity = identityOf tx
        , producerEnvelope = envelopeOfTx tx
        }
  where
    tx = txOf (syntheticBody (fromIntegral bound))

withProducers :: Maybe [Producer] -> Bundle
withProducers producers = sampleBundle{bundleProducers = producers}

fieldOf :: String -> ByteString -> Maybe Value
fieldOf name bytes = case eitherDecodeStrict bytes of
    Right (Object o) -> KeyMap.lookup (Key.fromString name) o
    _ -> Nothing

writing :: Spec
writing =
    describe "what it writes" $ do
        it
            "is version 1, with no producers key, when the bundle has no producers"
            $ do
                let bytes = encodeBundle (withProducers Nothing)
                fieldOf "version" bytes `shouldBe` Just (toJSON (1 :: Int))
                fieldOf "producers" bytes `shouldBe` Nothing
        it
            "is version 2, with the producers key, when the bundle has producers"
            $ do
                let bytes = encodeBundle (withProducers (Just [producerOf 2000]))
                fieldOf "version" bytes `shouldBe` Just (toJSON (2 :: Int))
                fieldOf "producers" bytes `shouldSatisfy` \case
                    Just (Array entries) -> length entries == 1
                    _ -> False
        it "is version 2 even when the list of producers is empty" $ do
            let bytes = encodeBundle (withProducers (Just []))
            fieldOf "version" bytes `shouldBe` Just (toJSON (2 :: Int))
            fieldOf "producers" bytes `shouldBe` Just (Array mempty)

reading :: Spec
reading =
    describe "what it reads" $ do
        it
            "reads a version 1 file as it did, ignoring a producers key it carries"
            $ do
                let v1 = encodeBundle (withProducers Nothing)
                    carrying = tamperJson (KeyMap.insert "producers" (Array mempty)) v1
                decodeBundle carrying `shouldBe` Right (withProducers Nothing)
                fmap encodeBundle (decodeBundle carrying) `shouldBe` Right v1
        it "refuses a version 2 file without producers, by the name field" $ do
            let v2 = encodeBundle (withProducers (Just []))
                without = tamperJson (KeyMap.delete "producers") v2
            case decodeBundle without of
                Left refusal ->
                    renderBundleRefusal refusal `shouldSatisfy` ("field:" `isPrefixOf`)
                Right _ -> expectationFailure "a version 2 bundle without producers was read"
        it
            "refuses a producers entry that is not an object, by the name field"
            $ do
                let v2 = encodeBundle (withProducers (Just []))
                    broken =
                        tamperJson
                            (KeyMap.insert "producers" (Array (pure (Number 1))))
                            v2
                case decodeBundle broken of
                    Left refusal ->
                        renderBundleRefusal refusal `shouldSatisfy` ("field:" `isPrefixOf`)
                    Right _ -> expectationFailure "a producer that is a number was read"
        it "refuses a version it does not read, by the name version" $ do
            let other =
                    tamperJson
                        (KeyMap.insert "version" (Number 3))
                        (encodeBundle sampleBundle)
            case decodeBundle other of
                Left refusal ->
                    renderBundleRefusal refusal `shouldSatisfy` ("version:" `isPrefixOf`)
                Right _ -> expectationFailure "version 3 was read"

-- | A bundle with no producers, or with some of any number.
genBundle :: Gen Bundle
genBundle = do
    producers <-
        frequency
            [ (1, pure Nothing)
            ,
                ( 4
                , Just
                    <$> (choose (0, 3) >>= \n -> vectorOf n (producerOf <$> choose (1, 5000)))
                )
            ]
    pure (withProducers producers)

roundTrip :: Spec
roundTrip =
    describe "decode after encode" $ do
        it
            "is the identity on every generated bundle, version 1 and version 2"
            $ property
            $ forAll genBundle
            $ \bundle ->
                decodeBundle (encodeBundle bundle) === Right bundle
        it "keeps the order of the producers" $ do
            let producers = map producerOf [30, 10, 20]
            fmap
                bundleProducers
                (decodeBundle (encodeBundle (withProducers (Just producers))))
                `shouldBe` Right (Just producers)
        it "writes the same bytes for the same bundle" $
            encodeBundle (withProducers (Just [producerOf 7]))
                `shouldBe` encodeBundle (withProducers (Just [producerOf 7]))
