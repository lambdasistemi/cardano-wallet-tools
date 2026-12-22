{- |
Module      : Cardano.Wallet.Tools.Wallet.SubmitWitnesses
Description : Where @submit@ looks for the witnesses, and what it says of it
License     : Apache-2.0

With @--witnesses@, @submit@ reads exactly the paths given: a file's own,
or every @.witness@ file of a directory, in name order. A file named on
its own is checked as it is. A file that only a directory listed is used
when it verifies against the body of a transaction of the bundle with a
key that transaction needs; every other file of the directory is set
aside and named, as is any file, named or listed, for a transaction the
chain already holds. Two files that witness one transaction with one key
are refused before any file is named. Without @--witnesses@, it reads for each transaction of
the bundle the file @sign@ writes for it, in the directory of the bundle,
and no other file there; a transaction whose file is not there is not an
error here, the plan refuses a witness that is still missing. A refusal
for a missing witness says where the witnesses were looked for.
-}
module Cardano.Wallet.Tools.Wallet.SubmitWitnesses
    ( Place (..)
    , placeOf
    , Origin (..)
    , WitnessFile (..)
    , Why (..)
    , readWitnessFiles
    , setAsideOffline
    , setAsideByNeed
    , renderSetAside
    , filesUsed
    , explainRefusal
    ) where

import Cardano.Ledger.Api.Tx.Out (TxOut)
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.TxIn (TxIn)
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , BundleTransaction (..)
    )
import Cardano.Wallet.Tools.Ledger.Envelope
    ( decodeWitnessEnvelope
    , renderEnvelopeRefusal
    )
import Cardano.Wallet.Tools.Ledger.Submit
    ( InclusionStatus
    , SubmitRefusal (..)
    , heldIn
    , matchWitnesses
    , neededKeysToSend
    , renderSubmitRefusal
    , witnessKeyHash
    , witnessTransaction
    )
import Cardano.Wallet.Tools.Sign (DetachedWitness)
import Cardano.Wallet.Tools.Wallet.WitnessName (witnessFileName)
import Control.Exception (IOException, try)
import Control.Monad (filterM, forM)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (toList)
import Data.List (intercalate, isSuffixOf, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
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

{- | How a witness file came to be read: named on its own, or listed from
a directory given with @--witnesses@.
-}
data Origin = Named | Listed
    deriving stock (Eq, Show)

-- | A witness, the file it came from, and how that file came to be read.
data WitnessFile = WitnessFile
    { foundFile :: FilePath
    , foundOrigin :: Origin
    , foundWitness :: DetachedWitness
    }
    deriving stock (Eq, Show)

{- | The witnesses of the place, each with the file it came from. A file
that cannot be read, or is not a witness, is refused by its name.
-}
readWitnessFiles
    :: Place
    -> Bundle
    -> IO (Either String [WitnessFile])
readWitnessFiles place bundle = case place of
    Given paths -> fmap concat . sequence <$> mapM given paths
    Beside directory -> do
        present <-
            filterM
                doesFileExist
                [ directory </> witnessFileName (bundleTxIdentity transaction)
                | transaction <- toList (bundleTransactions bundle)
                ]
        sequence <$> forM present (readOne Named)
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
                                    [ (Listed, path </> name)
                                    | name <- sort (filter (".witness" `isSuffixOf`) names)
                                    ]
                                )
                else pure (Right [(Named, path)])
        case listing of
            Left message -> pure (Left message)
            Right files -> sequence <$> forM files (uncurry readOne)
    readOne origin file =
        try (BS.readFile file) >>= \case
            Left (_ :: IOException) ->
                pure (Left ("cannot read the witness file: " <> file))
            Right bytes ->
                pure
                    ( fmap
                        (WitnessFile file origin)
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

-- | Why a file of a directory is set aside.
data Why
    = -- | its witness verifies against no transaction of the bundle
      VerifiesAgainstNone
    | -- | its witness carries a key no transaction of the bundle needs
      CarriesUnneededKey
    | -- | its witness is for a transaction the chain already holds
      ForHeldTransaction
    deriving stock (Eq, Show)

{- | The files of a directory whose witness verifies against no
transaction of the bundle, set aside; and the files that remain. A file
named on its own always remains.
-}
setAsideOffline
    :: Bundle -> [WitnessFile] -> ([WitnessFile], [(FilePath, Why)])
setAsideOffline bundle = foldr sorted ([], [])
  where
    sorted found (kept, aside)
        | foundOrigin found == Listed
        , Nothing <- witnessTransaction bundle (foundWitness found) =
            (kept, (foundFile found, VerifiesAgainstNone) : aside)
        | otherwise = (found : kept, aside)

{- | Of the files that remain, those whose witness will not be attached,
set aside; and the files that remain. A witness of a transaction the chain
already holds is never attached, named or listed. A witness of a
directory is not attached either when its key is not one its transaction
needs. When the inputs cannot be resolved no key is known and the second
rule sets nothing aside: the plan refuses the inputs by name.
-}
setAsideByNeed
    :: Bundle
    -> Map TxIn (TxOut ConwayEra)
    -> Map ByteString InclusionStatus
    -> [WitnessFile]
    -> ([WitnessFile], [(FilePath, Why)])
setAsideByNeed bundle resolved statuses =
    foldr sorted ([], [])
  where
    needed = neededKeysToSend bundle resolved statuses
    held identity =
        or
            [ bundleTxIdentity transaction == identity
                && heldIn statuses transaction
            | transaction <- toList (bundleTransactions bundle)
            ]
    unneeded identity keyHash =
        maybe
            False
            ( \keys ->
                not
                    ( keyHash
                        `Set.member` Map.findWithDefault Set.empty identity keys
                    )
            )
            needed
    sorted one (kept, aside)
        | Just identity <- witnessTransaction bundle (foundWitness one)
        , held identity =
            (kept, (foundFile one, ForHeldTransaction) : aside)
        | foundOrigin one == Listed
        , Just identity <- witnessTransaction bundle (foundWitness one)
        , unneeded identity (witnessKeyHash (foundWitness one)) =
            (kept, (foundFile one, CarriesUnneededKey) : aside)
        | otherwise = (one : kept, aside)

-- | The line that names a file set aside and says why.
renderSetAside :: (FilePath, Why) -> String
renderSetAside (file, why) =
    "witness file set aside: "
        <> file
        <> ": "
        <> case why of
            VerifiesAgainstNone ->
                "verifies against no transaction of the bundle"
            CarriesUnneededKey ->
                "carries a key no transaction of the bundle needs"
            ForHeldTransaction ->
                "is for a transaction already on the chain"

{- | The files whose witnesses belong to a transaction of the bundle, in the
order of the transactions; a file that belongs to none is not named.
-}
filesUsed :: Bundle -> [WitnessFile] -> [FilePath]
filesUsed bundle files =
    [ foundFile found
    | transaction <- toList (bundleTransactions bundle)
    , found <- files
    , Right paired <- [matchWitnesses bundle [foundWitness found]]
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
