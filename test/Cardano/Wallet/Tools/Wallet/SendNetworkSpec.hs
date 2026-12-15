{- |
Module      : Cardano.Wallet.Tools.Wallet.SendNetworkSpec
Description : send builds nothing until the settings, the provider and every address agree on the network
License     : Apache-2.0

The network the settings select, the network the provider says it
serves and the network of every address named (a recipient, and the
wallet's own) must be one. A difference is refused with the status of
@send@, naming every one of them; a provider that cannot say what it
serves means nothing is built or sent. The refusal comes before the
wallet's outputs or the parameters are read: the only call the chain has
answered is the one that asks what network it serves.
-}
module Cardano.Wallet.Tools.Wallet.SendNetworkSpec (spec) where

import Control.Monad (forM_)
import Data.List (isInfixOf)
import Data.Text qualified as T
import Support.Chain
import Support.Payment (payee, renderAddress)
import Support.Send
import System.Exit (ExitCode (..))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SendNetwork: one network, before anything is built"
        $ do
            it
                "the settings, the provider and the addresses all on one network pay (the control)"
                $ withWorld defaultHoldings (\s -> s{fsServed = Serves 7})
                $ \world -> do
                    (code, _, err) <- runTree world (lineOn world 7 testnetPayee)
                    (code, err) `shouldBe` (ExitSuccess, err)
                    submissions world >>= \ids -> length ids `shouldBe` 1
            it
                "a provider on another network than the settings is refused, naming both"
                $ withWorld defaultHoldings (\s -> s{fsServed = Serves 7})
                $ \world -> do
                    (code, out, err) <- runTree world (lineOn world 42 testnetPayee)
                    code `shouldBe` ExitFailure 27
                    out `shouldBe` ""
                    err `shouldSatisfy` isInfixOf "settings select network 42"
                    err `shouldSatisfy` isInfixOf "provider serves network 7"
                    nothingBuilt world
            it
                "a recipient of the main network on a test network is refused, naming the address"
                $ withWorld defaultHoldings id
                $ \world -> do
                    (code, out, err) <- runTree world (lineOn world 42 mainnetPayee)
                    code `shouldBe` ExitFailure 27
                    out `shouldBe` ""
                    err `shouldSatisfy` isInfixOf mainnetAddress
                    err `shouldSatisfy` isInfixOf "main network"
                    err `shouldSatisfy` isInfixOf "settings select network 42"
                    nothingBuilt world
            it
                "a recipient of a test network on the main network is refused, naming the address"
                $ withWorld defaultHoldings (\s -> s{fsServed = Serves 764824073})
                $ \world -> do
                    (code, out, err) <-
                        runTree world (lineOn world 764824073 testnetPayee)
                    code `shouldBe` ExitFailure 27
                    out `shouldBe` ""
                    err `shouldSatisfy` isInfixOf testnetAddress
                    err `shouldSatisfy` isInfixOf "test network"
                    err `shouldSatisfy` isInfixOf "settings select network 764824073"
                    nothingBuilt world
            it "when all three differ, one refusal names all of them" $
                withWorld defaultHoldings (\s -> s{fsServed = Serves 7}) $ \world -> do
                    (code, _, err) <- runTree world (lineOn world 42 mainnetPayee)
                    code `shouldBe` ExitFailure 27
                    err `shouldSatisfy` isInfixOf "settings select network 42"
                    err `shouldSatisfy` isInfixOf "provider serves network 7"
                    err `shouldSatisfy` isInfixOf mainnetAddress
                    nothingBuilt world
            describe
                "every recipient is weighed, wherever it stands among the others"
                $ do
                    it "recipients that all agree are paid (the control)" $
                        withWorld defaultHoldings id $ \world -> do
                            (code, _, err) <-
                                runTree world (linesOn world 42 (replicate 3 testnetPayee))
                            (code, err) `shouldBe` (ExitSuccess, err)
                    forM_ places $ \(n, i) ->
                        it
                            ( "a main network recipient at place "
                                <> show (i + 1)
                                <> " of "
                                <> show n
                                <> " on a test network is refused, naming it"
                            )
                            $ withWorld defaultHoldings id
                            $ \world -> do
                                (code, out, err) <-
                                    runTree
                                        world
                                        (linesOn world 42 (placed i mainnetPayee testnetPayee n))
                                code `shouldBe` ExitFailure 27
                                out `shouldBe` ""
                                err `shouldSatisfy` isInfixOf mainnetAddress
                                nothingBuilt world
                    forM_ places $ \(n, i) ->
                        it
                            ( "a test network recipient at place "
                                <> show (i + 1)
                                <> " of "
                                <> show n
                                <> " on the main network is refused, naming it"
                            )
                            $ withWorld defaultHoldings (\s -> s{fsServed = Serves 764824073})
                            $ \world -> do
                                (code, out, err) <-
                                    runTree
                                        world
                                        (linesOn world 764824073 (placed i testnetPayee mainnetPayee n))
                                code `shouldBe` ExitFailure 27
                                out `shouldBe` ""
                                err `shouldSatisfy` isInfixOf testnetAddress
                                nothingBuilt world
            describe
                "an answer that is for another network than the one asked is refused, whatever it says"
                $ forM_ [AboutServedNetwork, AboutOutputs, AboutParameters]
                $ \operation ->
                    it (show operation <> ": nothing is signed or sent") $
                        withWorld defaultHoldings (\s -> s{fsMistagged = [operation]}) $ \world -> do
                            (code, out, err) <- runTree world (lineOn world 42 testnetPayee)
                            code `shouldBe` ExitFailure 27
                            out `shouldBe` ""
                            err
                                `shouldSatisfy` isInfixOf "answered for network 43, not for network 42"
                            submissions world `shouldReturn` []
                            case operation of
                                AboutServedNetwork -> nothingBuilt world
                                _ -> pure ()
            it
                "a provider that cannot say what network it serves means nothing is built or sent"
                $ mapM_
                    ( \served -> withWorld defaultHoldings (\s -> s{fsServed = served}) $ \world -> do
                        (code, out, err) <- runTree world (lineOn world 42 testnetPayee)
                        code `shouldBe` ExitFailure 27
                        out `shouldBe` ""
                        err
                            `shouldSatisfy` isInfixOf "the provider cannot establish its network"
                        nothingBuilt world
                    )
                    [ServedUnavailable, ServedNotCovered]

-- every place among one, two and three recipients
places :: [(Int, Int)]
places = [(n, i) | n <- [1, 2, 3], i <- [0 .. n - 1]]

-- n recipients, the one at the place of the other kind, the rest of this one
placed :: Int -> String -> String -> Int -> [String]
placed place other rest n = [if j == place then other else rest | j <- [0 .. n - 1]]

-- the call of the chain that asks the network is the only one answered
nothingBuilt :: World -> Expectation
nothingBuilt world = do
    eventsOf world >>= (`shouldBe` [EvServed])
    submissions world `shouldReturn` []

testnetAddress :: String
testnetAddress = T.unpack (renderAddress payee)

-- the same payee, as an address of a test network
testnetPayee :: String
testnetPayee = testnetAddress <> " 5 ada"

mainnetPayee :: String
mainnetPayee = mainnetAddress <> " 5 ada"

-- a send of one recipient on a network named by the settings
lineOn :: World -> Int -> String -> [String]
lineOn world magic recipient = linesOn world magic [recipient]

-- a send of recipients on a network named by the settings
linesOn :: World -> Int -> [String] -> [String]
linesOn world magic recipients =
    ["send"]
        <> concat [["--to", r] | r <- recipients]
        <> [ "--signing-key"
           , worldKeyFile world
           , "--koios-url"
           , koiosUrl
           , "--network-magic"
           , show magic
           , "--yes"
           ]
