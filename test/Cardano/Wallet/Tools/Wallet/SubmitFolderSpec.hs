{- |
Module      : Cardano.Wallet.Tools.Wallet.SubmitFolderSpec
Description : A witness folder may hold the witnesses of other bundles
License     : Apache-2.0

A bundle of three chained transactions is submitted to a fake chain that
counts what it is sent. The directory given with @--witnesses@ holds the
witnesses the bundle needs, and besides them the three witnesses of a
second bundle (same key, other transactions) and a witness of a key no
transaction needs. @submit@ sends the bundle from the witnesses it needs,
names every other file on standard error before the first send, and
attaches none of them. The controls keep the refusals that stay: a
witness still missing, a file named on its own, a file that cannot be
read or decoded, a key witnessed twice.
-}
module Cardano.Wallet.Tools.Wallet.SubmitFolderSpec (spec) where

import Cardano.Wallet.Tools.Sign (DetachedWitness)
import Control.Monad (forM_, when)
import Data.ByteString qualified as BS
import Data.List (elemIndex, findIndex, isInfixOf, sort)
import Support.Chain
import Support.Ledger
import Support.Offline (headOf)
import Support.Wallet (Run (..), viaCwt)
import System.Directory (createDirectory, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SubmitFolder: a witness folder may hold other witnesses"
        $ do
            uses
            namesWhatItSetAside
            missing
            namedFiles
            unreadable
            sameKey
            docs

-- | The text that says a witness verifies against no transaction.
noTransaction :: String
noTransaction = "verifies against no transaction of the bundle"

-- | The text that says a witness carries a key no transaction needs.
noNeed :: String
noNeed = "carries a key no transaction of the bundle needs"

{- | The files a folder holds besides the witnesses of the bundle: the
three witnesses of another bundle, under the names of their own
transactions, and a witness of a key no transaction needs. Each with
the reason it is set aside. The names are chosen so that name order
interleaves them with the witnesses the bundle needs.
-}
extras :: Scenario -> [(FilePath, String, DetachedWitness)]
extras s =
    [ (name, noTransaction, witness)
    | tx <- otherBundle
    , let (name, witness) = witnessFor fixedKey tx
    ]
        <> [
               ( "0-stranger.witness"
               , noNeed
               , witnessOver strangerKey (headOf (scTxs s))
               )
           ,
               ( "z-stranger.witness"
               , noNeed
               , witnessOver strangerKey (last (scTxs s))
               )
           ]
  where
    -- the same funding and key, other validity bounds: other bodies
    otherBundle = chainOf [20000, 20000, 20000]

-- | A scenario whose witness folder also holds the extras.
withExtras
    :: (Scenario -> [(FilePath, String, DetachedWitness)] -> IO a) -> IO a
withExtras act =
    withScenarioOf
        [10000, 10000, 10000]
        ( \f ->
            f
                { fsAfterSubmission = \sent ->
                    when (sent == 1) (hPutStrLn stderr "SENT-FIRST")
                }
        )
        $ \s -> do
            let held = extras s
            writeWitnessFiles
                (scWitnessDir s)
                [(name, witness) | (name, _, witness) <- held]
            act s held

-- | Every witness file of the folder that the bundle needs.
needed :: Scenario -> [FilePath]
needed s =
    [scWitnessDir s </> fst (witnessFor fixedKey tx) | tx <- scTxs s]

uses :: Spec
uses = describe "folder-uses-what-fits" $ do
    it
        "sends the bundle from the witnesses it needs, whatever else the folder holds"
        $ withExtras
        $ \s _ -> do
            fakeSetPlans (scFake s) (replicate 3 (Accept 0))
            (code, _, _) <- runSubmit s
            code `shouldBe` ExitSuccess
            sentIds (scFake s) `shouldReturn` idsOf (scTxs s)
    it "attaches to each transaction only the witness of the key it needs" $
        withExtras $ \s _ -> do
            fakeSetPlans (scFake s) (replicate 3 (Accept 0))
            (code, _, _) <- runSubmit s
            code `shouldBe` ExitSuccess
            sent <- fakeSent (scFake s)
            map (witnessesIn . txFromCbor) sent
                `shouldBe` [[snd (witnessFor fixedKey tx)] | tx <- scTxs s]
    it
        "announces as used exactly the witness files it used, in the order of the transactions"
        $ withExtras
        $ \s _ -> do
            fakeSetPlans (scFake s) (replicate 3 (Accept 0))
            (code, _, err) <- runSubmit s
            code `shouldBe` ExitSuccess
            [l | l <- lines err, "witness file:" `isInfixOf` l]
                `shouldBe` ["cwt: witness file: " <> f | f <- needed s]

namesWhatItSetAside :: Spec
namesWhatItSetAside = describe "set-aside-named" $ do
    it "names each file it set aside with why, each on a line of its own" $
        withExtras $ \s held -> do
            fakeSetPlans (scFake s) (replicate 3 (Accept 0))
            (code, _, err) <- runSubmit s
            code `shouldBe` ExitSuccess
            forM_ held $ \(name, why, _) ->
                [l | l <- lines err, (scWitnessDir s </> name) `isInfixOf` l]
                    `shouldSatisfy` \case
                        [line] -> why `isInfixOf` line
                        _ -> False
    it "names no file it used as set aside" $
        withExtras $ \s _ -> do
            fakeSetPlans (scFake s) (replicate 3 (Accept 0))
            (code, _, err) <- runSubmit s
            code `shouldBe` ExitSuccess
            forM_ (needed s) $ \f ->
                [ l
                | l <- lines err
                , f `isInfixOf` l
                , noTransaction `isInfixOf` l || noNeed `isInfixOf` l
                ]
                    `shouldBe` []
    it "names them in name order, before anything is sent" $
        withExtras $ \s held -> do
            fakeSetPlans (scFake s) (replicate 3 (Accept 0))
            (code, _, err) <- runSubmit s
            code `shouldBe` ExitSuccess
            let path (name, _, _) = scWitnessDir s </> name
                ordered = sort (map path held)
                position p = findIndex (p `isInfixOf`) (lines err)
                sentAt = elemIndex "SENT-FIRST" (lines err)
            map position ordered `shouldSatisfy` notElem Nothing
            map position ordered `shouldBe` sort (map position ordered)
            -- the first send is marked on standard error by the fake chain
            sentAt `shouldSatisfy` (/= Nothing)
            maximum (map position ordered) `shouldSatisfy` (< sentAt)
    it
        "names what it set aside when the run is then refused, before anything is sent"
        $ withExtras
        $ \s held -> do
            removeFile
                (scWitnessDir s </> fst (witnessFor fixedKey (last (scTxs s))))
            (code, _, err) <- runSubmit s
            code `shouldBe` ExitFailure 10
            forM_ held $ \(name, _, _) ->
                err `shouldSatisfy` isInfixOf (scWitnessDir s </> name)
            sentIds (scFake s) `shouldReturn` []

missing :: Spec
missing = describe "missing-still-refused"
    $ it
        "refuses with status 10 a needed witness the folder lacks, naming the key hash and the folder, before anything is sent"
    $ withExtras
    $ \s _ -> do
        let lastTx = last (scTxs s)
        removeFile (scWitnessDir s </> fst (witnessFor fixedKey lastTx))
        (code, _, err) <- runSubmit s
        code `shouldBe` ExitFailure 10
        case [l | l <- lines err, "needs a witness for the key hash" `isInfixOf` l] of
            [line] ->
                forM_
                    [ hexOf (keyHashBytes fixedKey)
                    , hexOf (identityOf lastTx)
                    , scWitnessDir s
                    ]
                    $ \needle -> line `shouldSatisfy` isInfixOf needle
            other -> expectationFailure ("the refusal lines: " <> show other)
        sentIds (scFake s) `shouldReturn` []

namedFiles :: Spec
namedFiles = describe "named-files-unchanged" $ do
    it
        "refuses a named file of another bundle, beside a folder that holds the needed witnesses"
        $ withScenario
        $ \s -> do
            let (name, witness) = witnessFor fixedKey (headOf (chainOf [20000, 20000, 20000]))
                file = scDir s </> name
            writeWitnessFiles (scDir s) [(name, witness)]
            (code, _, err) <-
                runSubmitArgs (scFake s) (submitArgs s <> ["--witnesses", file])
            code `shouldBe` ExitFailure 10
            err `shouldSatisfy` isInfixOf noTransaction
            sentIds (scFake s) `shouldReturn` []
    it "refuses a named file whose key no transaction needs" $
        withScenario $ \s -> do
            let file = scDir s </> "stranger.witness"
            writeWitnessFiles
                (scDir s)
                [("stranger.witness", witnessOver strangerKey (headOf (scTxs s)))]
            (code, _, err) <-
                runSubmitArgs (scFake s) (submitArgs s <> ["--witnesses", file])
            code `shouldBe` ExitFailure 10
            err `shouldSatisfy` isInfixOf (hexOf (keyHashBytes strangerKey))
            sentIds (scFake s) `shouldReturn` []
    it
        "refuses, found beside the bundle, a file of another bundle under the name of a transaction"
        $ withScenario
        $ \s -> do
            let besideNames = [fst (witnessFor fixedKey tx) | tx <- scTxs s]
                foreign' = witnessOver fixedKey (headOf (chainOf [20000, 20000, 20000]))
            -- the witnesses of the bundle, where sign writes them, with the
            -- second one replaced by a witness of another bundle
            forM_ (zip [0 :: Int ..] (scTxs s)) $ \(i, tx) ->
                writeWitnessFiles
                    (scDir s)
                    [
                        ( besideNames !! i
                        , if i == 1 then foreign' else witnessOver fixedKey tx
                        )
                    ]
            (code, _, err) <-
                runSubmitArgs
                    (scFake s)
                    ( filter
                        (\a -> a /= "--witnesses" && a /= scWitnessDir s)
                        (submitArgs s)
                    )
            code `shouldBe` ExitFailure 10
            err `shouldSatisfy` isInfixOf noTransaction
            sentIds (scFake s) `shouldReturn` []

unreadable :: Spec
unreadable = describe "unreadable-still-refused" $ do
    it
        "refuses a .witness file of the folder that is not a witness, naming it"
        $ withExtras
        $ \s _ -> do
            BS.writeFile
                (scWitnessDir s </> "garbage.witness")
                "not a witness envelope"
            (code, _, err) <- runSubmit s
            code `shouldBe` ExitFailure 10
            err `shouldSatisfy` isInfixOf "garbage.witness"
            err `shouldSatisfy` isInfixOf "is not a witness"
            sentIds (scFake s) `shouldReturn` []
    it
        "refuses a .witness entry of the folder that cannot be read, naming it"
        $ withExtras
        $ \s _ -> do
            createDirectory (scWitnessDir s </> "unreadable.witness")
            (code, _, err) <- runSubmit s
            code `shouldBe` ExitFailure 10
            err `shouldSatisfy` isInfixOf "unreadable.witness"
            sentIds (scFake s) `shouldReturn` []

sameKey :: Spec
sameKey = describe "same-key-twice"
    $ it
        "refuses two files of the folder that witness one transaction with one key, whatever else it holds"
    $ withExtras
    $ \s _ -> do
        writeWitnessFiles
            (scWitnessDir s)
            [("again.witness", witnessOver fixedKey (headOf (scTxs s)))]
        (code, _, err) <- runSubmit s
        code `shouldBe` ExitFailure 10
        err `shouldSatisfy` isInfixOf (hexOf (keyHashBytes fixedKey))
        err `shouldSatisfy` isInfixOf "needs no witness"
        sentIds (scFake s) `shouldReturn` []

docs :: Spec
docs = describe "docs" $ do
    it
        "the help of --witnesses says the files of a directory that do not fit are set aside"
        $ do
            run <- viaCwt ["submit", "--help"] ""
            runExit run `shouldBe` ExitSuccess
            unwords (words (runOut run)) `shouldSatisfy` isInfixOf "set aside"
    it "docs/wallet.md says the same of submit" $ do
        page <- readFile "docs/wallet.md"
        unwords (words page) `shouldSatisfy` isInfixOf "set aside"
