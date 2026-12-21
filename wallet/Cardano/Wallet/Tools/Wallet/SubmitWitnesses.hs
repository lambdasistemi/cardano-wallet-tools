{-# LANGUAGE TupleSections #-}

{- |
Module      : Cardano.Wallet.Tools.Wallet.SubmitWitnesses
Description : Where @submit@ looks for the witnesses, and what it says of it
License     : Apache-2.0

With @--witnesses@, @submit@ reads exactly the paths given: a file's own,
or every @.witness@ file of a directory, in name order. Without it, it
reads for each transaction of the bundle the file @sign@ writes for it,
in the directory of the bundle, and no other file there; a transaction
whose file is not there is not an error here, the plan refuses a witness
that is still missing. A refusal for a missing witness says where the
witnesses were looked for.
-}
module Cardano.Wallet.Tools.Wallet.SubmitWitnesses
    ( Place (..)
    , placeOf
    , readWitnessFiles
    , filesUsed
    , explainRefusal
    ) where

import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , BundleTransaction (..)
    )
import Cardano.Wallet.Tools.Ledger.Envelope
    ( decodeWitnessEnvelope
    , renderEnvelopeRefusal
    )
import Cardano.Wallet.Tools.Ledger.Submit
    ( SubmitRefusal (..)
    , matchWitnesses
    , renderSubmitRefusal
    )
import Cardano.Wallet.Tools.Sign (DetachedWitness)
import Cardano.Wallet.Tools.Wallet.WitnessName (witnessFileName)
import Control.Exception (IOException, try)
import Control.Monad (filterM, forM)
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.Foldable (toList)
import Data.List (intercalate, isSuffixOf, sort)
import Data.Map.Strict qualified as Map
import System.Directory
    ( doesDirectoryExist
    , doesFileExist
    , listDirectory
    )
import System.FilePath (takeDirectory, (</>))

-- | Where the witnesses are looked for.
data Place
    = -- | the paths given with @--witnesses@
      Given [FilePath]
    | -- | the directory of the bundle, for the files @sign@ writes there
      Beside FilePath
    deriving stock (Eq, Show)

-- | The place for a bundle file and the paths given with @--witnesses@.
placeOf :: FilePath -> [FilePath] -> Place
placeOf bundlePath = \case
    [] -> Beside (takeDirectory bundlePath)
    paths -> Given paths

{- | The witnesses of the place, each with the file it came from. A file
that cannot be read, or is not a witness, is refused by its name.
-}
readWitnessFiles
    :: Place
    -> Bundle
    -> IO (Either String [(FilePath, DetachedWitness)])
readWitnessFiles place bundle = case place of
    Given paths -> fmap concat . sequence <$> mapM given paths
    Beside directory -> do
        present <-
            filterM
                doesFileExist
                [ directory </> witnessFileName (bundleTxIdentity transaction)
                | transaction <- toList (bundleTransactions bundle)
                ]
        sequence <$> forM present readOne
  where
    given path = do
        directory <- doesDirectoryExist path
        listing <-
            if directory
                then
                    try (listDirectory path) >>= \case
                        Left (_ :: IOException) ->
                            pure (Left ("cannot read the witness directory: " <> path))
                        Right names ->
                            pure
                                ( Right
                                    ( map (path </>) (sort (filter (".witness" `isSuffixOf`) names))
                                    )
                                )
                else pure (Right [path])
        case listing of
            Left message -> pure (Left message)
            Right files -> sequence <$> forM files readOne
    readOne file =
        try (BS.readFile file) >>= \case
            Left (_ :: IOException) ->
                pure (Left ("cannot read the witness file: " <> file))
            Right bytes ->
                pure
                    ( fmap
                        (file,)
                        ( first
                            ( \refusal ->
                                "the witness file "
                                    <> file
                                    <> " is not a witness: "
                                    <> renderEnvelopeRefusal refusal
                            )
                            (decodeWitnessEnvelope bytes)
                        )
                    )

{- | The files whose witnesses belong to a transaction of the bundle, in the
order of the transactions; a file that belongs to none is not named.
-}
filesUsed :: Bundle -> [(FilePath, DetachedWitness)] -> [FilePath]
filesUsed bundle files =
    [ file
    | transaction <- toList (bundleTransactions bundle)
    , (file, witness) <- files
    , Right paired <- [matchWitnesses bundle [witness]]
    , Map.member (bundleTxIdentity transaction) paired
    ]

{- | The line of a refusal. A missing witness says where the witnesses were
looked for, and the file name that was expected there.
-}
explainRefusal :: Place -> SubmitRefusal -> String
explainRefusal place refusal = case (refusal, place) of
    (SubmitWitnessMissing _ identity, Beside directory) ->
        base
            <> "; looked in the directory of the bundle, "
            <> directory
            <> ", for "
            <> witnessFileName identity
    (SubmitWitnessMissing _ _, Given paths) ->
        base
            <> "; looked only at the paths given with --witnesses: "
            <> intercalate ", " paths
    _ -> base
  where
    base = renderSubmitRefusal refusal
