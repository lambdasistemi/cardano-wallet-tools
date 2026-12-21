{- |
Module      : Cardano.Wallet.Tools.Wallet.BundleProfileSpec
Description : What @cwt bundle check@ reads of a bundle another tool wrote
License     : Apache-2.0

The bundle a Singular writes and the bundle this repository writes are
one profile, and the command reads it the way the other tools do: a
state token that is present and null is a state token that is absent,
and a transaction envelope is typed with either label of the unsigned
transaction. What it refuses it refuses by name. The command is run as a
process on files, with the status of the tree's refusal.
-}
module Cardano.Wallet.Tools.Wallet.BundleProfileSpec (spec) where

import Cardano.Wallet.Tools.Ledger.Bundle
import Cardano.Wallet.Tools.Ledger.Envelope (TextEnvelope (..))
import Control.Monad (forM_)
import Data.Aeson (Value (Number))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (isPrefixOf)
import Support.Ledger
import Support.Vault (withTempDir)
import Support.Wallet
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.BundleProfile: what bundle check reads"
        $ do
            describe "the state token" $ do
                it "present and null is read" $
                    accepted (encodeBundle sampleBundle)
                it "is read as absent when absent, the same bundle" $
                    accepted
                        (tamperJson (KeyMap.delete "stateToken") (encodeBundle sampleBundle))
                it "is read as text, whatever the text" $
                    accepted
                        ( encodeBundle
                            sampleBundle{bundleStateToken = Just "{\"opaque\": 1} not parsed"}
                        )
                it "is refused when it is neither text nor null" $
                    refused
                        "field"
                        ( tamperJson
                            (KeyMap.insert "stateToken" (Number 3))
                            (encodeBundle sampleBundle)
                        )
            describe "the type of a transaction envelope" $ do
                forM_ ["Unwitnessed Tx ConwayEra", "Tx ConwayEra"] $ \label ->
                    it ("is read when it is " <> show label) $
                        accepted (encodeBundle (labelled label))
                it "is refused when it is a witnessed transaction" $
                    refused
                        "envelope-type"
                        (encodeBundle (labelled "Witnessed Tx ConwayEra"))
  where
    labelled label =
        withFirst
            ( \t ->
                t
                    { bundleTxEnvelope =
                        (bundleTxEnvelope t){envelopeType = label}
                    }
            )

-- | The bundle bytes are read: the summary of the bundle alone.
accepted :: ByteString -> Expectation
accepted bytes = do
    run <- checking bytes
    runExit run `shouldBe` ExitSuccess
    withoutNoRulesLine (runErr run) `shouldBe` ""
    runOut run
        `shouldSatisfy` isPrefixOf "ok: transactions="

{- | The bundle bytes are refused by the check of that name, with the
status of the refusal of @bundle check@.
-}
refused :: String -> ByteString -> Expectation
refused check bytes = do
    run <- checking bytes
    runExit run `shouldBe` ExitFailure 22
    runOut run `shouldBe` ""
    withoutNoRulesLine (runErr run)
        `shouldSatisfy` isPrefixOf (check <> ":")

checking :: ByteString -> IO Run
checking bytes = withTempDir "bundle-profile" $ \dir -> do
    let file = dir </> "bundle.json"
    BS.writeFile file bytes
    viaCwt ["bundle", "check", file] ""
