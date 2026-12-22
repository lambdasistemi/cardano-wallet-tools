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
import Data.List (isInfixOf, isSuffixOf, sort, sortOn)
import Data.Ord (Down (..))
import Support.Chain
import Support.Ledger
import Support.Offline (headOf)
import Support.Wallet (Run (..), viaCwt)
import System.Directory (copyFile, createDirectory, removeFile)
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
            twice
            resumed
            early
            undecodableNamed
            docs

-- | The text that says a witness verifies against no transaction.
noTransaction :: String
noTransaction = "verifies against no transaction of the bundle"

-- | The text that says a witness carries a key no transaction needs.
noNeed :: String
noNeed = "carries a key no transaction of the bundle needs"

-- | A file a folder holds besides the witnesses of the bundle, why it is set aside.
type Held = (FilePath, String, DetachedWitness)

{- | The files a folder holds besides the witnesses of the bundle: the
three witnesses of another bundle, under the names of their own
transactions, and a witness of a key no transaction needs. Each with
the reason it is set aside. The names are chosen so that name order
interleaves them with the witnesses the bundle needs.
-}
extras :: Scenario -> [Held]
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
withExtras :: (Scenario -> [Held] -> IO a) -> IO a
withExtras = withExtrasOf id

-- | The same on a chain adjusted as given.
withExtrasOf
    :: (FakeSetup -> FakeSetup) -> (Scenario -> [Held] -> IO a) -> IO a
withExtrasOf adjust act =
    withScenarioOf
        [10000, 10000, 10000]
        ( \f ->
            adjust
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

{- | What standard error holds of the files read, whole: a line for each
file used, in the order of the transactions, then a line for each file
set aside with why, in name order, each on a line of its own.
-}
report :: Scenario -> [Held] -> [FilePath] -> [String]
report s held used = reportOf used (inFolder s held)

-- | The lines for the files set aside, in name order, each with why.
asideLines :: Scenario -> [Held] -> [String]
asideLines s held = reportOf [] (inFolder s held)

-- | The files of the folder, with the reason each is set aside.
inFolder :: Scenario -> [Held] -> [(FilePath, String)]
inFolder s held = [(scWitnessDir s </> name, why) | (name, why, _) <- held]

-- | The whole report: the files used, then the files set aside in name order.
reportOf :: [FilePath] -> [(FilePath, String)] -> [String]
reportOf used asides =
    ["cwt: witness file: " <> f | f <- used]
        <> [ "cwt: witness file set aside: " <> path <> ": " <> why
           | (path, why) <- sort asides
           ]

-- | The reason for a witness of a transaction the chain already holds.
heldReason :: String
heldReason = "is for a transaction already on the chain"

-- | The first transaction of the scenario is already on the chain.
firstHeld :: FakeSetup -> FakeSetup
firstHeld f = f{fsHeld = [identityOf (headOf (chainOf [10000, 10000, 10000]))]}

namesWhatItSetAside :: Spec
namesWhatItSetAside = describe "set-aside-named" $ do
    it
        "names each file it set aside with why, in name order, apart from the files it used, before the first send"
        $ withExtras
        $ \s held -> do
            fakeSetPlans (scFake s) (replicate 3 (Accept 0))
            (code, _, err) <- runSubmit s
            code `shouldBe` ExitSuccess
            -- the first send is marked on standard error by the fake chain
            lines err `shouldBe` report s held (needed s) <> ["SENT-FIRST"]
    it
        "names them all, none as used, when the run is then refused for a witness still missing, before anything is sent"
        $ withExtras
        $ \s held -> do
            let lastTx = last (scTxs s)
            removeFile (scWitnessDir s </> fst (witnessFor fixedKey lastTx))
            (code, _, err) <- runSubmit s
            code `shouldBe` ExitFailure 10
            case reverse (lines err) of
                refusal : reported -> do
                    refusal `shouldSatisfy` isInfixOf "needs a witness for the key hash"
                    reverse reported
                        `shouldBe` report s held (take 2 (needed s))
                [] -> expectationFailure "standard error is empty"
            sentIds (scFake s) `shouldReturn` []
    it
        "the pinned report rejects extras reported as used, out of order, or without a reason"
        $ withExtras
        $ \s held -> do
            let right = report s held (needed s)
                (usedLines, asides) = splitAt 3 right
                paths = [scWitnessDir s </> name | (name, _, _) <- held]
            forM_
                [ -- every extra reported as used, in reverse order, no reasons
                  usedLines <> ["cwt: witness file: " <> p | p <- sortDown paths]
                , -- the reasons dropped
                  usedLines <> ["cwt: witness file set aside: " <> p | p <- sort paths]
                , -- the reasons kept, the order reversed
                  usedLines <> reverse asides
                , -- the used files reported after the set-aside ones
                  asides <> usedLines
                ]
                $ \wrong -> wrong `shouldNotBe` right
  where
    sortDown = sortOn Down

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

{- | Whether a text says what a directory's extra files come to: the ones
that fit no transaction of the bundle are named on standard error and set
aside.
-}
says :: String -> Bool
says text =
    all
        (`isInfixOf` unwords (words text))
        [ "fits no transaction of the bundle"
        , "named on standard error and set aside"
        , "for a transaction already on the chain"
        ]

docs :: Spec
docs = describe "docs" $ do
    it
        "the help of --witnesses says the extra files of a directory are named on standard error and set aside"
        $ do
            run <- viaCwt ["submit", "--help"] ""
            runExit run `shouldBe` ExitSuccess
            runOut run `shouldSatisfy` says
    it "docs/wallet.md says the same of submit" $ do
        page <- readFile "docs/wallet.md"
        page `shouldSatisfy` says
    it "a text that sets the extra files aside silently does not say it" $ do
        "--witnesses PATH: a witness file, or a directory of them; a file that fits no transaction of the bundle is set aside silently"
            `shouldSatisfy` (not . says)
        "extra files are set aside" `shouldSatisfy` (not . says)

-- | The two copies of a witness that the set-aside rule must not hide.
twice :: Spec
twice = describe "same-key-twice, before anything is set aside" $ do
    it
        "refuses two files of the folder that witness one transaction with one key nobody needs, naming the key hash, and announces nothing"
        $ withExtras
        $ \s _ -> do
            -- the stranger's witness of the first transaction, copied under
            -- another name: set aside once, it is a witness for nobody; twice,
            -- it is two witnesses of one transaction with one key
            copyFile
                (scWitnessDir s </> "0-stranger.witness")
                (scWitnessDir s </> "1-stranger-copy.witness")
            (code, _, err) <- runSubmit s
            code `shouldBe` ExitFailure 10
            err `shouldSatisfy` isInfixOf (hexOf (keyHashBytes strangerKey))
            -- nothing is announced, used or set aside, before this check passes
            length (lines err) `shouldBe` 1
            sentIds (scFake s) `shouldReturn` []
    it
        "refuses them as well when the transaction is already on the chain, and announces nothing"
        $ withExtrasOf firstHeld
        $ \s _ -> do
            copyFile
                (scWitnessDir s </> "0-stranger.witness")
                (scWitnessDir s </> "1-stranger-copy.witness")
            (code, _, err) <- runSubmit s
            code `shouldBe` ExitFailure 10
            err `shouldSatisfy` isInfixOf (hexOf (keyHashBytes strangerKey))
            length (lines err) `shouldBe` 1
            sentIds (scFake s) `shouldReturn` []

-- | A rerun, with the first transaction already on the chain.
resumed :: Spec
resumed = describe "set-aside-named, on a rerun" $ do
    it
        "sets aside, as for a transaction already on the chain, every witness of it in the folder, the stranger's and the bundle's own, and reports as used only the files it attaches"
        $ withExtrasOf firstHeld
        $ \s held -> do
            fakeSetPlans (scFake s) (replicate 2 (Accept 0))
            (code, _, err) <- runSubmit s
            code `shouldBe` ExitSuccess
            let firstOwn = scWitnessDir s </> fst (witnessFor fixedKey (headOf (scTxs s)))
                asides =
                    [ ( path
                      , if "0-stranger.witness" `isSuffixOf` path then heldReason else why
                      )
                    | (path, why) <- inFolder s held
                    ]
                        <> [(firstOwn, heldReason)]
            lines err
                `shouldBe` reportOf (drop 1 (needed s)) asides <> ["SENT-FIRST"]
            sentIds (scFake s) `shouldReturn` drop 1 (idsOf (scTxs s))
    it
        "sets aside a witness of it named on its own, and names it with the others"
        $ withExtrasOf firstHeld
        $ \s held -> do
            let (name, witness) = witnessFor fixedKey (headOf (scTxs s))
                file = scDir s </> name
            -- the bundle's own witness of the first transaction, taken out of
            -- the folder and named on its own beside the directory
            removeFile (scWitnessDir s </> name)
            writeWitnessFiles (scDir s) [(name, witness)]
            fakeSetPlans (scFake s) (replicate 2 (Accept 0))
            (code, _, err) <-
                runSubmitArgs (scFake s) (submitArgs s <> ["--witnesses", file])
            code `shouldBe` ExitSuccess
            let asides =
                    [ ( path
                      , if "0-stranger.witness" `isSuffixOf` path then heldReason else why
                      )
                    | (path, why) <- inFolder s held
                    ]
                        <> [(file, heldReason)]
            lines err
                `shouldBe` reportOf (drop 1 (needed s)) asides <> ["SENT-FIRST"]
            sentIds (scFake s) `shouldReturn` drop 1 (idsOf (scTxs s))

-- | A refusal that comes before the chain is read still names what the directory set aside.
early :: Spec
early = describe "set-aside-named, before any later refusal" $ do
    it
        "names the files that fit no transaction before the refusal of a file named on its own"
        $ withExtras
        $ \s held -> do
            let (name, witness) = witnessFor fixedKey (headOf (chainOf [20000, 20000, 20000]))
                file = scDir s </> name
            writeWitnessFiles (scDir s) [(name, witness)]
            (code, _, err) <-
                runSubmitArgs (scFake s) (submitArgs s <> ["--witnesses", file])
            code `shouldBe` ExitFailure 10
            init (lines err) `shouldBe` offline s held
            last (lines err) `shouldSatisfy` isInfixOf noTransaction
            sentIds (scFake s) `shouldReturn` []
    it "names them before the refusal of a network that differs" $
        withExtras $ \s held -> do
            setBundleMagic s 43
            (code, _, err) <- runSubmit s
            code `shouldBe` ExitFailure 10
            take (length (offline s held)) (lines err) `shouldBe` offline s held
            err `shouldSatisfy` isInfixOf "the networks differ"
            sentIds (scFake s) `shouldReturn` []
    it "names them before the failure of a chain read" $
        withExtrasOf (\f -> f{fsServed = ServedUnavailable}) $ \s held -> do
            (code, _, err) <- runSubmit s
            code `shouldNotBe` ExitSuccess
            take (length (offline s held)) (lines err) `shouldBe` offline s held
            sentIds (scFake s) `shouldReturn` []
  where
    -- what is known of the directory before the chain is read: the files
    -- that verify against no transaction
    offline s held = asideLines s [h | h@(_, why, _) <- held, why == noTransaction]

-- | A file that cannot be decoded refuses before any witness is sorted.
undecodableNamed :: Spec
undecodableNamed = describe "unreadable-still-refused, after a directory"
    $ it
        "refuses a named file that is not a witness, naming it, and says nothing of the directory"
    $ withExtras
    $ \s _ -> do
        let file = scDir s </> "garbage.witness"
        BS.writeFile file "not a witness envelope"
        (code, _, err) <-
            runSubmitArgs (scFake s) (submitArgs s <> ["--witnesses", file])
        code `shouldBe` ExitFailure 10
        -- nothing has been set aside yet, so there is nothing to name
        lines err
            `shouldSatisfy` \case
                [line] -> file `isInfixOf` line && "is not a witness" `isInfixOf` line
                _ -> False
        sentIds (scFake s) `shouldReturn` []
