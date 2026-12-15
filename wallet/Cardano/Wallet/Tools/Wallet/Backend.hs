{- |
Module      : Cardano.Wallet.Tools.Wallet.Backend
Description : The chain as the wallet commands see it, supplied by the host
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The chain backend of the wallet: a read provider and a submitter of
haskell-lockness, both free of sessions. A command that touches the
chain does so only through this record, which the host hands to the
runner; the offline commands never call it. It is named for the wallet,
not for submitting, so that a command that reads more (a later @send@)
extends the record and not the runner.

The library builds the backend a program ships from the provider
settings: the Koios backend of haskell-lockness. A host may pass any
other.
-}
module Cardano.Wallet.Tools.Wallet.Backend
    ( ChainBackend (..)
    , unavailableChainBackend
    , ProviderSettings (..)
    , koiosChainBackend
    , trySync
    ) where

import Control.Exception
    ( SomeAsyncException
    , SomeException
    , fromException
    , tryJust
    )
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32)
import Lockness.Koios (Config (..), defaultConfig, koiosProvider)
import Lockness.Koios.Submitter (koiosSubmitter)
import Lockness.Seam.Objects
    ( Network (..)
    , Refusal (RefuseUnavailable)
    , UnavailableRefusal (..)
    )
import Lockness.Seam.Provider (Provider (..))
import Lockness.Submit (SubmitResult (NotKnown), Submitter (..))

-- | What the wallet reads the chain with and submits to it with.
data ChainBackend = ChainBackend
    { chainProvider :: Provider
    -- ^ every read names its chain point or asks at the tip
    , chainSubmitter :: Submitter
    -- ^ one submission per call, never retried
    }

{- | A backend that cannot be reached, for the reason given: every read is
refused as unavailable and nothing is submitted.
-}
unavailableChainBackend :: Text -> ChainBackend
unavailableChainBackend reason =
    ChainBackend
        { chainProvider =
            Provider
                { providerOutputs = const refused
                , providerProtocolParameters = const refused
                , providerNetworkTime = const refused
                , providerScriptRegistered = const refused
                , providerMintRecord = const refused
                , providerHistory = const refused
                , providerInclusion = const refused
                , providerTransactions = const refused
                , providerLineage = const refused
                , providerTip = const refused
                , providerServedNetwork = const refused
                , providerProfile = const refused
                , providerPoints = const refused
                }
        , chainSubmitter =
            Submitter (const (pure (NotKnown reason)))
        }
  where
    refused = pure (Left (RefuseUnavailable (UnavailableRefusal reason)))

{- | Where the chain is read and submitted to, as the settings of the tree
give it.
-}
data ProviderSettings = ProviderSettings
    { koiosUrl :: String
    -- ^ the base URL of the Koios API
    , koiosTokenFile :: Maybe FilePath
    -- ^ a file holding a bearer token; its content is never printed
    , koiosNetworkTime :: Maybe FilePath
    -- ^ a directory of pinned network time, for the reads that need it
    , koiosMagic :: Word32
    -- ^ the network the settings select
    }
    deriving stock (Eq, Show)

{- | The Koios backend of haskell-lockness for the settings. A
configuration the backend refuses (a URL that is none, a token file that
cannot be read) gives a backend that is unavailable for that reason: the
command that needs it refuses, naming the reason, and a command that does
not need it is not affected.
-}
koiosChainBackend :: ProviderSettings -> IO ChainBackend
koiosChainBackend settings = do
    provider <- koiosProvider config
    submitter <- koiosSubmitter config
    pure $ case (provider, submitter) of
        (Right p, Right s) -> ChainBackend p s
        (Left reason, _) -> unavailableChainBackend reason
        (_, Left reason) -> unavailableChainBackend reason
  where
    config =
        ( defaultConfig
            (Network (fromIntegral (koiosMagic settings)))
            (T.pack (koiosUrl settings))
        )
            { configTokenFile = koiosTokenFile settings
            }

{- | Run an action and give its failure, unless the failure is asynchronous:
a deadline or a cancellation reaches the code that set it and is not
reported as a failure of the read.
-}
trySync :: IO a -> IO (Either SomeException a)
trySync =
    tryJust
        ( \e -> case fromException e of
            Just (_ :: SomeAsyncException) -> Nothing
            Nothing -> Just e
        )
