{- |
Module      : Cardano.Wallet.Tools.Wallet.ChainParametersSpec
Description : The protocol parameters of the provider become the ledger's, and no cost model of a language the network lacks
License     : Apache-2.0

A payment reads four parameters of the provider's record: the fee per
byte, the fixed fee, the coins per output byte and the protocol version.
They become the ledger's parameters value for value, compared here with
parameters written from the ledger's own types. A network started in
Conway may serve no cost model for a language (the development network
behind the facade has none for PlutusV2) and the provider then gives an
empty list for it: the ledger values never build a zero-length model, and
whatever the lists hold, the parameters of a payment are the same.
-}
module Cardano.Wallet.Tools.Wallet.ChainParametersSpec (spec) where

import Cardano.Ledger.Api.PParams (ppCostModelsL)
import Cardano.Ledger.Plutus.CostModels qualified as Ledger
import Cardano.Ledger.Plutus.Language (Language (..))
import Cardano.Wallet.Tools.Wallet.Chain (parametersOf)
import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.Int (Int64)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Lens.Micro ((^.))
import Lockness.Koios (defaultConfig, koiosProvider)
import Lockness.Seam.Objects
    ( CostModels (..)
    , Network (..)
    , OperationAnswer (..)
    , ProtocolParameters (..)
    , ProtocolParametersRequest (..)
    , ReadAt (..)
    )
import Lockness.Seam.Provider (Provider (..))
import Support.Chain (walletParameters)
import Support.Loopback (withServing)
import Support.Payment (testParams)
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.ChainParameters: the provider's parameters as the ledger's"
        $ do
            it
                "are the fee per byte, the fixed fee, the coins per output byte and the version, value for value"
                $ parametersOf walletParameters `shouldBe` Right testParams
            it
                "leave the language with an empty cost-model list out, as the devnet's answer has it"
                $ do
                    let devnet =
                            walletParameters
                                { ppCostModels = CostModels [1, 2, 3] [] [-4, 5]
                                }
                    parametersOf devnet `shouldBe` Right testParams
                    fmap (^. ppCostModelsL) (parametersOf devnet)
                        `shouldBe` Right mempty
            it
                "the development network's own answer, read by the provider that ships, gives parameters with no model for the language it lacks"
                $ do
                    body <- BS.readFile "test/fixtures/devnet/cli_protocol_params.json"
                    let fixture = either error id (Aeson.eitherDecodeStrict' body) :: Value
                    withServing [("/api/v1/cli_protocol_params", body)] $ \url -> do
                        provider <-
                            either (fail . T.unpack) pure
                                =<< koiosProvider (defaultConfig (Network 42) (T.pack url))
                        answer <-
                            either (fail . show) (pure . answerValue)
                                =<< providerProtocolParameters
                                    provider
                                    (ProtocolParametersRequest (Network 42) AtTip)
                        -- the record is the facade's: real models for two languages, none for PlutusV2
                        length (costPlutusV1 (ppCostModels answer))
                            `shouldBe` costsIn "PlutusV1" fixture
                        length (costPlutusV3 (ppCostModels answer))
                            `shouldBe` costsIn "PlutusV3" fixture
                        costPlutusV2 (ppCostModels answer) `shouldBe` []
                        costsIn "PlutusV1" fixture `shouldSatisfy` (> 100)
                        costsIn "PlutusV3" fixture `shouldSatisfy` (> 100)
                        parameters <- either (fail . T.unpack) pure (parametersOf answer)
                        -- the ledger's models hold no model of PlutusV2, and none of no costs
                        let models = parameters ^. ppCostModelsL
                        Map.member PlutusV2 (Ledger.costModelsValid models) `shouldBe` False
                        Map.elems (Ledger.costModelsValid models)
                            `shouldSatisfy` not . any (null . Ledger.getCostModelParams)
                        -- nothing of it anywhere in the models, an invalid one included
                        show models `shouldSatisfy` (not . isInfixOf "PlutusV2")
                        -- and the rest is the facade's: fee, fixed fee, coins per byte
                        ppMinFeeA answer
                            `shouldBe` fromInteger (numberIn "txFeePerByte" fixture)
                        ppMinFeeB answer
                            `shouldBe` fromInteger (numberIn "txFeeFixed" fixture)
                        ppCoinsPerUtxoByte answer
                            `shouldBe` fromInteger (numberIn "utxoCostPerByte" fixture)
            it "read no cost model of any language, whatever the lists hold" $
                mapM_
                    ( \models ->
                        fmap
                            (^. ppCostModelsL)
                            (parametersOf walletParameters{ppCostModels = models})
                            `shouldBe` Right mempty
                    )
                    [ CostModels [] [] []
                    , CostModels [1] [2] [3]
                    , CostModels [] [7, 8] []
                    ]

-- | How many costs a facade answer states for a language.
costsIn :: Text -> Value -> Int
costsIn language = \case
    Object o
        | Just (Object models) <- KM.lookup "costModels" o
        , Just (Array costs) <- KM.lookup (Key.fromText language) models ->
            length costs
    _ -> error ("no cost model " <> T.unpack language)

-- | A whole number of a facade answer.
numberIn :: Text -> Value -> Integer
numberIn name = \case
    Object o
        | Just (Number n) <- KM.lookup (Key.fromText name) o
        , Just whole <- toBoundedInteger n ->
            toInteger (whole :: Int64)
    _ -> error ("no whole number " <> T.unpack name)
