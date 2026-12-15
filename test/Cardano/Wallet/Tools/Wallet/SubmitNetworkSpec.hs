{- |
Module      : Cardano.Wallet.Tools.Wallet.SubmitNetworkSpec
Description : The bundle, the settings and the provider agree on the network before anything is sent
License     : Apache-2.0

The network of the bundle, the network the settings select and the
network the provider reports from its genesis must be one. Any
difference, and a provider that cannot say what network it serves,
refuses sending and names all three, each against the source it came
from: the refusal says "the bundle is for network B, the settings select
network S, the provider's network is P", so that two values swapped between
sources are a different sentence. Where the rows can, the three values
are distinct.
-}
module Cardano.Wallet.Tools.Wallet.SubmitNetworkSpec (spec) where

import Control.Monad (forM_)
import Data.List (isInfixOf)
import Data.Word (Word32)
import Support.Chain
import System.Exit (ExitCode (..))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SubmitNetwork: one network, three witnesses of it"
        $ do
            it
                "the bundle, the settings and the provider all on 42 send the bundle (the control)"
                $ scenarioWith (Serves 42)
                $ \s -> do
                    fakeSetPlans (scFake s) (replicate 3 (Accept 0))
                    (code, _, _) <- runWith s 42 "42"
                    code `shouldBe` ExitSuccess
                    sentIds (scFake s) `shouldReturn` idsOf (scTxs s)
            forM_
                [ ("all three differ", 41, "43", Serves 44, ExitFailure 10, "44")
                ,
                    ( "only the provider differs"
                    , 42
                    , "42"
                    , Serves 44
                    , ExitFailure 10
                    , "44"
                    )
                ,
                    ( "the settings differ from bundle and provider"
                    , 42
                    , "43"
                    , Serves 42
                    , ExitFailure 10
                    , "42"
                    )
                ,
                    ( "the bundle differs from settings and provider"
                    , 41
                    , "43"
                    , Serves 43
                    , ExitFailure 10
                    , "43"
                    )
                ,
                    ( "the provider cannot read its genesis"
                    , 41
                    , "43"
                    , ServedUnavailable
                    , ExitFailure 12
                    , "unknown"
                    )
                ,
                    ( "the provider does not cover the question"
                    , 41
                    , "43"
                    , ServedNotCovered
                    , ExitFailure 10
                    , "unknown"
                    )
                ,
                    ( "the provider cannot read its genesis and the two local networks agree"
                    , 42
                    , "42"
                    , ServedUnavailable
                    , ExitFailure 12
                    , "unknown"
                    )
                ,
                    ( "the provider does not cover the question and the two local networks agree"
                    , 42
                    , "42"
                    , ServedNotCovered
                    , ExitFailure 10
                    , "unknown"
                    )
                ]
                $ \(label, bundleMagic, settings, served, status, provider) ->
                    it
                        ( "refuses sending when "
                            <> label
                            <> ", each network against its source"
                        )
                        $ scenarioWith served
                        $ \s -> do
                            (code, _, err) <- runWith s bundleMagic settings
                            code `shouldBe` status
                            forM_
                                [ "the bundle is for network " <> show bundleMagic
                                , "the settings select network " <> settings
                                , "the provider's network is " <> provider
                                ]
                                $ \fragment ->
                                    err `shouldSatisfy` isInfixOf fragment
                            sentIds (scFake s) `shouldReturn` []
  where
    scenarioWith served =
        withScenarioOf [10000, 10000, 10000] (\f -> f{fsServed = served})
    runWith
        :: Scenario -> Word32 -> String -> IO (ExitCode, String, String)
    runWith s bundleMagic settings = do
        setBundleMagic s bundleMagic
        runSubmitArgs (scFake s) (withMagic settings (submitArgs s))
    withMagic magic args =
        takeWhile (/= "--network-magic") args <> ["--network-magic", magic]
