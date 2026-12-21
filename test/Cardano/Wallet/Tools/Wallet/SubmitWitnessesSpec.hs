{- |
Module      : Cardano.Wallet.Tools.Wallet.SubmitWitnessesSpec
Description : @submit@ finds the witnesses @sign@ wrote, and says which it used
License     : Apache-2.0

A bundle of three chained transactions is submitted to a fake chain that
counts what it is sent. The witnesses are put where @sign@ writes them,
in the directory of the bundle, each under @\<transaction identity\>.witness@,
and @submit@ is run without @--witnesses@. Each row is a control with one
fault: a witness file of another transaction in the same directory, a
file that is not named by an identity, a path given with @--witnesses@
beside a complete set of defaults.
-}
module Cardano.Wallet.Tools.Wallet.SubmitWitnessesSpec (spec) where

import Control.Monad (forM, forM_)
import Data.ByteString qualified as BS
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, sort, tails)
import Support.Chain
import Support.Ledger
import Support.Offline (cwtOn, writeVaultOf)
import Support.Wallet (Run (..), viaCwt)
import System.Directory
    ( copyFile
    , createDirectory
    , listDirectory
    , removeFile
    )
import System.Exit (ExitCode (..))
import System.FilePath (takeExtension, (</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SubmitWitnesses: submit finds the witnesses sign wrote"
        $ do
            beside
            named
            missing
            explicit
            signThenSubmit
            docs

-- | The arguments of @submit@ with the @--witnesses@ option left out.
withoutWitnessOption :: Scenario -> [String]
withoutWitnessOption s =
    filter
        (\a -> a /= "--witnesses" && a /= scWitnessDir s)
        (submitArgs s)

{- | Put the witnesses where @sign@ writes them: the directory of the
bundle, each under the name of its transaction.
-}
besideTheBundle :: Scenario -> IO [FilePath]
besideTheBundle s =
    forM (scTxs s) $ \tx -> do
        let (name, _) = witnessFor fixedKey tx
        copyFile (scWitnessDir s </> name) (scDir s </> name)
        pure (scDir s </> name)

-- | The positions at which the text occurs in the other.
occurrences :: String -> String -> [Int]
occurrences needle hay =
    [ i
    | (i, rest) <- zip [0 ..] (tails hay)
    , needle `isInfixOf` take (length needle) rest
    ]

beside :: Spec
beside = describe "witnesses-beside-the-bundle" $ do
    it
        "sends the three transactions from the witness files beside the bundle, with no --witnesses"
        $ withScenario
        $ \s -> do
            _ <- besideTheBundle s
            fakeSetPlans (scFake s) (replicate 3 (Accept 0))
            (code, _, err) <- runSubmitArgs (scFake s) (withoutWitnessOption s)
            (code, "needs a witness" `isInfixOf` err)
                `shouldBe` (ExitSuccess, False)
            sentIds (scFake s) `shouldReturn` idsOf (scTxs s)
    it
        "does not read a witness file of another transaction in the same directory"
        $ withScenario
        $ \s -> do
            _ <- besideTheBundle s
            -- a witness of some other bundle's transaction, under its own name
            let other = witnessOverMessage fixedKey "another bundle's transaction"
            writeWitnessFiles
                (scDir s)
                [(hexOf (BS.pack [1 .. 32]) <> ".witness", other)]
            fakeSetPlans (scFake s) (replicate 3 (Accept 0))
            (code, _, err) <- runSubmitArgs (scFake s) (withoutWitnessOption s)
            (code, err) `shouldSatisfy` \(c, e) ->
                c == ExitSuccess
                    && not ("verifies against no transaction" `isInfixOf` e)
            sentIds (scFake s) `shouldReturn` idsOf (scTxs s)
    it "never opens a malformed .witness file of the directory" $
        withScenario $ \s -> do
            _ <- besideTheBundle s
            BS.writeFile (scDir s </> "garbage.witness") "not a witness envelope"
            fakeSetPlans (scFake s) (replicate 3 (Accept 0))
            (code, _, err) <- runSubmitArgs (scFake s) (withoutWitnessOption s)
            (code, "garbage.witness" `isInfixOf` err)
                `shouldBe` (ExitSuccess, False)
            sentIds (scFake s) `shouldReturn` idsOf (scTxs s)
    it "never opens an unreadable .witness entry of the directory" $
        withScenario $ \s -> do
            _ <- besideTheBundle s
            -- a directory cannot be read as a file, by anyone
            createDirectory (scDir s </> "unreadable.witness")
            fakeSetPlans (scFake s) (replicate 3 (Accept 0))
            (code, _, err) <- runSubmitArgs (scFake s) (withoutWitnessOption s)
            (code, "unreadable.witness" `isInfixOf` err)
                `shouldBe` (ExitSuccess, False)
            sentIds (scFake s) `shouldReturn` idsOf (scTxs s)
    it "does not read a witness file whose name is not an identity" $
        withScenario $ \s -> do
            _ <- besideTheBundle s
            -- the same witness as the first transaction's, under another name:
            -- read as well, it would be a second witness for a covered key
            copyFile
                (scDir s </> fst (witnessFor fixedKey (firstOf s)))
                (scDir s </> "copy.witness")
            fakeSetPlans (scFake s) (replicate 3 (Accept 0))
            (code, _, _) <- runSubmitArgs (scFake s) (withoutWitnessOption s)
            code `shouldBe` ExitSuccess
            sentIds (scFake s) `shouldReturn` idsOf (scTxs s)

named :: Spec
named = describe "files-named" $ do
    it
        "names each witness file it used, in the order of the transactions, without --witnesses"
        $ withScenario
        $ \s -> do
            files <- besideTheBundle s
            fakeSetPlans (scFake s) (replicate 3 (Accept 0))
            (code, _, err) <- runSubmitArgs (scFake s) (withoutWitnessOption s)
            code `shouldBe` ExitSuccess
            inOrder files err
    it
        "names each witness file it used, in the order of the transactions, with --witnesses"
        $ withScenario
        $ \s -> do
            let files = [scWitnessDir s </> fst (witnessFor fixedKey tx) | tx <- scTxs s]
                -- given in the reverse of the order of the transactions
                given = concat [["--witnesses", f] | f <- reverse files]
            fakeSetPlans (scFake s) (replicate 3 (Accept 0))
            (code, _, err) <-
                runSubmitArgs
                    (scFake s)
                    (take 2 (submitArgs s) <> given <> drop 4 (submitArgs s))
            code `shouldBe` ExitSuccess
            inOrder files err
  where
    inOrder files err = do
        forM_ files $ \f -> length (occurrences f err) `shouldBe` 1
        let positions = [first1 (occurrences f err) | f <- files]
        positions `shouldBe` sort positions

missing :: Spec
missing = describe "missing-names-the-place" $ do
    it
        "names the key hash, the directory of the bundle and the file name it expected, without --witnesses"
        $ withScenario
        $ \s -> do
            _ <- besideTheBundle s
            let lastTx = last (scTxs s)
                expected = fst (witnessFor fixedKey lastTx)
            removeFile (scDir s </> expected)
            (code, _, err) <- runSubmitArgs (scFake s) (withoutWitnessOption s)
            code `shouldBe` ExitFailure 10
            -- the one line of the refusal holds the exact key hash and the place
            refusalLine err
                `shouldSatisfy` holdsAll
                    [ hexOf (keyHashBytes fixedKey)
                    , hexOf (identityOf lastTx)
                    , scDir s
                    , expected
                    ]
            sentIds (scFake s) `shouldReturn` []
    it "names the paths given, with --witnesses" $
        withScenario $ \s -> do
            let firstFile =
                    scWitnessDir s </> fst (witnessFor fixedKey (firstOf s))
            (code, _, err) <-
                runSubmitArgs
                    (scFake s)
                    ( take 2 (submitArgs s)
                        <> ["--witnesses", firstFile]
                        <> drop 4 (submitArgs s)
                    )
            code `shouldBe` ExitFailure 10
            refusalLine err
                `shouldSatisfy` holdsAll
                    [hexOf (keyHashBytes fixedKey), firstFile]
            sentIds (scFake s) `shouldReturn` []

explicit :: Spec
explicit = describe "explicit-unchanged"
    $ it
        "with --witnesses, reads exactly the paths given and adds nothing from beside the bundle"
    $ withScenario
    $ \s -> do
        besides <- besideTheBundle s
        let firstFile =
                scWitnessDir s </> fst (witnessFor fixedKey (firstOf s))
        (code, _, err) <-
            runSubmitArgs
                (scFake s)
                ( take 2 (submitArgs s)
                    <> ["--witnesses", firstFile]
                    <> drop 4 (submitArgs s)
                )
        code `shouldBe` ExitFailure 10
        err `shouldSatisfy` isInfixOf "needs a witness for the key hash"
        forM_ (drop 1 besides) $ \f -> err `shouldSatisfy` (not . isInfixOf f)
        sentIds (scFake s) `shouldReturn` []

signThenSubmit :: Spec
signThenSubmit = describe "sign-then-submit"
    $ it
        "signs a bundle with the command and submits it with neither --witnesses nor --out"
    $ withScenario
    $ \s -> do
        let vault = scDir s </> "key.age"
        writeVaultOf vault fixedKey
        signed <-
            cwtOn
                (scDir s)
                [ "sign"
                , scBundle s
                , "--signing-key-vault"
                , vault
                , "--passphrase-fd"
                , "3"
                ]
        runExit signed `shouldBe` ExitSuccess
        written <-
            filter ((== ".witness") . takeExtension) <$> listDirectory (scDir s)
        length written `shouldBe` 3
        fakeSetPlans (scFake s) (replicate 3 (Accept 0))
        (code, _, err) <- runSubmitArgs (scFake s) (withoutWitnessOption s)
        (code, err) `shouldSatisfy` \(c, e) ->
            c == ExitSuccess && not ("needs a witness" `isInfixOf` e)
        sentIds (scFake s) `shouldReturn` idsOf (scTxs s)

docs :: Spec
docs = describe "docs" $ do
    it "the help of submit says where it looks without --witnesses" $ do
        run <- viaCwt ["submit", "--help"] ""
        runExit run `shouldBe` ExitSuccess
        let flat = unwords (words (runOut run))
        flat `shouldSatisfy` isInfixOf "directory of the bundle"
        flat `shouldSatisfy` isInfixOf "<transaction identity>.witness"
    it "docs/wallet.md says the same of submit" $ do
        page <- readFile "docs/wallet.md"
        let flat = unwords (words page)
        flat `shouldSatisfy` isInfixOf "directory of the bundle"
        flat `shouldSatisfy` isInfixOf "<transaction identity>.witness"
    it
        "docs/bundle.md shows sign then submit of one bundle without the option"
        $ do
            page <- readFile "docs/bundle.md"
            let flow = commandsAfterSign (lines page)
            -- the first submit after a sign, with the lines it continues onto
            flow `shouldSatisfy` (not . null)
            forM_ flow $ \c -> c `shouldSatisfy` (not . isInfixOf "--witnesses")

-- | The first transaction of the scenario's bundle.
firstOf :: Scenario -> ConwayTx
firstOf s = case scTxs s of
    tx : _ -> tx
    [] -> error "the scenario has no transaction"

-- | The first of the positions, or a position no text has.
first1 :: [Int] -> Int
first1 = \case
    p : _ -> p
    [] -> -1

{- | The line of standard error that refuses a missing witness: exactly one
such line, or nothing.
-}
refusalLine :: String -> String
refusalLine err =
    case filter ("needs a witness for the key hash" `isInfixOf`) (lines err) of
        [line] -> line
        _ -> ""

-- | Whether the line holds every one of the texts.
holdsAll :: [String] -> String -> Bool
holdsAll needles line = all (`isInfixOf` line) needles

{- | Each @cwt submit bundle.json@ command that comes after a @cwt sign
bundle.json@ line, whole: the line and the lines a trailing backslash
continues it onto.
-}
commandsAfterSign :: [String] -> [String]
commandsAfterSign page =
    [ unwords command
    | (_, submit : rest) <- afterSign
    , "cwt submit bundle.json" `isPrefixOf` submit
    , let command = submit : continuation submit rest
    ]
  where
    afterSign =
        [ (i, drop i page)
        | i <- [firstSign + 1 .. length page - 1]
        ]
    firstSign =
        case [ i | (i, l) <- zip [0 :: Int ..] page, "cwt sign bundle.json" `isPrefixOf` l
             ] of
            i : _ -> i
            [] -> length page
    continuation line rest
        | "\\" `isSuffixOf` line = case rest of
            next : more -> next : continuation next more
            [] -> []
        | otherwise = []
