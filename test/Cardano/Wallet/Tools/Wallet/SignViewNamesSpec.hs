{-# LANGUAGE RecordWildCards #-}

{- |
Module      : Cardano.Wallet.Tools.Wallet.SignViewNamesSpec
Description : Every address and key on the view has a name and a source
License     : Apache-2.0

The view of @cwt sign@, by the requirements of the names on it: beside
every address and key hash, who it is and which file says so, and which
entry of the bundle's signer list its key is. Expected rows are written
from the addresses and hashes the ledger gives and the labels the spec
writes; the recorded views of the treasury and vendor bundles are compared
with what the program says.
-}
module Cardano.Wallet.Tools.Wallet.SignViewNamesSpec (spec) where

import Cardano.Crypto.DSIGN (Ed25519DSIGN, SignKeyDSIGN)
import Cardano.Ledger.Address (Addr)
import Cardano.Ledger.Api.Tx.Out (TxOut, mkBasicTxOut)
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Keys (coerceKeyRole)
import Cardano.Ledger.Mary.Value (MaryValue (..))
import Cardano.Ledger.Metadata (Metadatum (..))
import Cardano.Tx.RuleSet (RuleSetPackage)
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , decodeBundle
    , encodeBundle
    )
import Codec.Binary.Bech32 qualified as Bech32
import Control.Monad (forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List
    ( intercalate
    , isInfixOf
    , isPrefixOf
    , isSuffixOf
    , sort
    , stripPrefix
    , (\\)
    )
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Lens.Micro ((&))
import Support.BeforeSigning (asBefore)
import Support.Ledger
import Support.LocalOverlay
    ( entitiesOf
    , inertPackage
    , payerOverlay
    )
import Support.Offline (cwtWith, skeyEnvelope, writeVaultOf)
import Support.Resolution
    ( References (..)
    , noReferences
    , outRef
    , refText
    , targetOf
    )
import Support.RuleRuns (keyFileArgs, signWith)
import Support.SignView
import Support.SignViewFlow (adaFigure, readUtf8)
import Support.SignViewNames
import Support.SignViewScripts
    ( accountBech32
    , accountOf
    , withWithdrawals
    )
import Support.Vault (withTempDir)
import Support.Wallet (Run (..))
import System.Directory (createDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck
    ( forAll
    , ioProperty
    , shuffle
    , sublistOf
    , (===)
    )

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SignViewNames: every address and key on the view has a name and a source"
        $ do
            oneRendering
            nothingBare
            mineAndMarks
            addressesAsLabels
            onlyTheTwoFiles
            signerList
            sameOwner
            referenceInputs
            signingLine
            recordedViews

-- * The lines the view must say

namesLine :: String
namesLine =
    "names: from the rule set package, or from your local overlay when marked [mine]; unnamed: neither names it"

noNamesLine :: String
noNamesLine =
    "names: none, no rule set package is applied; every address and key is unnamed"

address :: SignKeyDSIGN Ed25519DSIGN -> String
address = spelled . addressOf

keyHex :: SignKeyDSIGN Ed25519DSIGN -> String
keyHex = hex . keyHashBytes

-- | An output row.
outputRow :: Int -> String -> String -> Integer -> String
outputRow index owner said lovelace =
    "  output "
        <> show index
        <> ": "
        <> owner
        <> " "
        <> said
        <> " "
        <> adaFigure lovelace
        <> " ADA, 0 assets"

-- | What the rows of the net flow say after their figure.
netFlowOwners :: [String] -> [String]
netFlowOwners view =
    [ T.unpack (T.drop 5 owner)
    | line <-
        takeWhile ("    " `isPrefixOf`) $
            drop 1 (dropWhile (/= "  net flow by owner:") view)
    , let owner = snd (T.breakOn "ADA  " (T.pack line))
    , not (T.null owner)
    ]

withoutPayer :: String -> String
withoutPayer owner
    | " (fee payer)" `isSuffixOf` owner =
        take (length owner - length (" (fee payer)" :: String)) owner
    | otherwise = owner

-- * A transaction about one key

{- | A transaction that spends, reads and puts up as collateral an output of
the key, pays it, returns collateral to it and requires it.
-}
aboutKey :: SignKeyDSIGN Ed25519DSIGN -> (ConwayTx, ConwayTx)
aboutKey key = (transaction, producer)
  where
    producer = producerOf 1 [keyOutputOf key 10_000_000]
    spent = [outRef producer 0]
    transaction =
        targetOf (References spent spent spent) [keyOutputOf key 6_000_000]
            & withCollateralReturn (keyOutputOf key 1_000_000)
            & withRequiredSigners [keyHashBytes key]

keyBundle :: SignKeyDSIGN Ed25519DSIGN -> Bundle
keyBundle key =
    signedBy
        [addressText (addressOf key)]
        (v2Bundle [transaction] [producer])
  where
    (transaction, producer) = aboutKey key

{- | Every row of the view of 'keyBundle' that shows the key, carries the
name, the mark of the key's place in the signer list where it has one, and
nothing else.
-}
namesEverywhere
    :: SignKeyDSIGN Ed25519DSIGN -> String -> [String] -> Expectation
namesEverywhere key name view = do
    let owner = address key
        said = "(" <> name <> ")"
        marked = said <> " [bundle signer 1]"
        (_, producer) = aboutKey key
        input =
            "    "
                <> refText (outRef producer 0)
                <> " "
                <> owner
                <> " "
                <> marked
                <> " "
                <> adaFigure 10_000_000
                <> " ADA, 0 assets"
    view `shouldContain` ["  1: " <> owner <> " " <> said]
    view `shouldContain` [outputRow 0 owner marked 6_000_000]
    -- the input, the collateral input and the reference input
    length (filter (== input) view) `shouldBe` 3
    view
        `shouldContain` [ "  collateral return: "
                            <> owner
                            <> " "
                            <> marked
                            <> " "
                            <> adaFigure 1_000_000
                            <> " ADA, 0 assets"
                        ]
    view `shouldContain` ["    " <> keyHex key <> " " <> marked]
    map withoutPayer (netFlowOwners view)
        `shouldBe` [ if name == "unnamed"
                        then owner <> " " <> marked
                        else name <> " [bundle signer 1]"
                   ]

-- | A package that names the entities, and one key no transaction has.
packageOf :: FilePath -> [Declared] -> IO RuleSetPackage
packageOf dir entities =
    namingPackage dir $
        entities
            <> [Declared "unrelated" PaymentKey (BS.replicate 28 0xee) Nothing]

named :: Text -> SignKeyDSIGN Ed25519DSIGN -> Declared
named label key = Declared label PaymentKey (keyHashBytes key) Nothing

-- * One name, one rendering

oneRendering :: Spec
oneRendering = describe "one rendering of a name" $ do
    it
        "gives the package's labels, then the own keys file's marked [mine], each group in alphabetical order, on every row"
        $ withTempDir "names"
        $ \dir -> do
            package <-
                packageOf
                    dir
                    [named "zeta" strangerKey, named "alpha" strangerKey]
            own <-
                ownFile
                    dir
                    [ Described (named "yard" strangerKey)
                    , Described (named "bee" strangerKey)
                    ]
            namesEverywhere
                strangerKey
                "alpha, zeta, bee [mine], yard [mine]"
                (viewWith (Just package) (Just own) (keyBundle strangerKey))
    it "says unnamed on every such row when neither file names the key" $
        withTempDir "names" $ \dir -> do
            package <- packageOf dir []
            namesEverywhere
                strangerKey
                "unnamed"
                (viewWith (Just package) Nothing (keyBundle strangerKey))
    it "says unnamed on every such row with no rule set" $
        namesEverywhere
            strangerKey
            "unnamed"
            (viewWith Nothing Nothing (keyBundle strangerKey))
    modifyMaxSuccess (const 20)
        $ prop
            "orders each group alphabetically and puts the package's group first"
        $ forAll ((,) <$> labels <*> labels)
        $ \(inPackage, inOwn) -> ioProperty . withTempDir "names" $ \dir -> do
            package <- packageOf dir (map (`named` strangerKey) inPackage)
            own <-
                ownFile dir (map (Described . (`named` strangerKey)) inOwn)
            let view =
                    viewWith (Just package) (Just own) (keyBundle strangerKey)
                expected =
                    case map T.unpack (sort inPackage)
                        <> map ((<> " [mine]") . T.unpack) (sort inOwn) of
                        [] -> "unnamed"
                        names -> intercalate ", " names
            pure $
                [line | line <- view, "  output 0: " `isPrefixOf` line]
                    === [ outputRow
                            0
                            (address strangerKey)
                            ("(" <> expected <> ") [bundle signer 1]")
                            6_000_000
                        ]
  where
    labels =
        sublistOf ["alpha", "bee", "carrot", "dune", "ember", "yard"]
            >>= shuffle

-- * Nothing bare

nothingBare :: Spec
nothingBare = describe "nothing bare" $ do
    let Everything{..} = everything
        resolved = signedBy signerAddresses (v2Bundle [target] producers)
        plain = viewWith Nothing Nothing resolved
    it "follows every address and hash of every kind of row with a name" $ do
        bareIdentifiers plain `shouldBe` []
        occurrences `shouldSatisfy` (not . null)
        sort (shownOccurrences plain) `shouldBe` sort occurrences
    it "does so under a rule set, the voters included" $
        withTempDir "names" $ \dir -> do
            package <- packageOf dir declared
            let view = viewWith (Just package) Nothing resolved
            bareIdentifiers view `shouldBe` []
            sort (shownOccurrences view)
                `shouldBe` sort ((occurrences \\ flowNamed) <> underRules)
            -- the two owners left out of that list are there by name
            forM_ ["carol", "vault"] $ \name ->
                filter (("ADA  " <> name) `isInfixOf`) view
                    `shouldSatisfy` ((== 1) . length)
    it "does so when the inputs cannot be resolved" $ do
        let view =
                viewWith
                    Nothing
                    Nothing
                    (signedBy signerAddresses (v1Bundle [target]))
        view `shouldSatisfy` any (": unresolved" `isInfixOf`)
        bareIdentifiers view `shouldBe` []
        -- what only the resolution of an input says is not shown
        sort (shownOccurrences view)
            `shouldBe` sort
                [ occurrence
                | occurrence@(kind, _) <- occurrences
                , kind
                    `notElem` [ "net flow by owner"
                              , "inputs"
                              , "collateral inputs"
                              , "reference inputs"
                              , "Byron input"
                              ]
                ]
    it
        "refuses a view with one name taken out, for every kind of row that shows an address or a hash"
        $ withTempDir "names"
        $ \dir -> do
            package <- packageOf dir declared
            let mutants =
                    withoutName plain
                        <> withoutName (viewWith (Just package) Nothing resolved)
            forM_
                [ "net flow by owner"
                , "bundle signer"
                , "output"
                , "required signers"
                , "inputs"
                , "collateral inputs"
                , "collateral return"
                , "reference inputs"
                , "Byron input"
                , "certificates"
                , "withdrawals"
                , "redeemers reward"
                , "redeemers voting"
                ]
                $ \kind -> map fst mutants `shouldContain` [kind]
            forM_ mutants $ \(_, mutant) ->
                bareIdentifiers mutant `shouldSatisfy` (not . null)
    it "refuses a name with nothing visible in it" $
        forM_ ["( )", "([mine] , )", "( [mine])", "(\x3164)"] $ \blank -> do
            let mutant = onFirstOutput (replaced "(unnamed)" blank) plain
            mutant `shouldNotBe` plain
            bareIdentifiers mutant `shouldSatisfy` (not . null)
    it "refuses a tab on a row a person reads, after a bare key too" $ do
        let mutant =
                onFirstOutput (replaced " (unnamed)" "\t") plain
        mutant `shouldNotBe` plain
        bareIdentifiers mutant `shouldSatisfy` (not . null)
        bareIdentifiers (onFirstOutput (<> "\t") plain)
            `shouldSatisfy` (not . null)
    it "refuses a view where one of two showings of a key is bare or gone" $ do
        let first = onFirstOutput (replaced " (unnamed)" "") plain
            gone = filter (not . isPrefixOf "  output 0: ") plain
        forM_ [first, gone] $ \mutant -> do
            mutant `shouldNotBe` plain
            sort (shownOccurrences mutant)
                `shouldNotBe` sort occurrences

-- | The view with its first output row changed.
onFirstOutput :: (String -> String) -> [String] -> [String]
onFirstOutput change view =
    [ if "  output 0: " `isPrefixOf` line then change line else line
    | line <- view
    ]

-- | The line with the first showing of one piece replaced by another.
replaced :: String -> String -> String -> String
replaced old new line = case stripPrefix old line of
    Just rest -> new <> rest
    Nothing -> case line of
        [] -> []
        c : rest -> c : replaced old new rest

-- * What [mine] means, and what a label cannot do

mineAndMarks :: Spec
mineAndMarks = describe "[mine] and the marks" $ do
    it
        "marks [mine] the name an own keys file gives to an identifier the package declares, though the file does not describe it"
        $ withTempDir "names"
        $ \dir -> do
            package <- packageOf dir [named "vault" strangerKey]
            own <- ownFile dir [PointsAt "me" (keyHashBytes strangerKey)]
            namesEverywhere
                strangerKey
                "vault, me [mine]"
                (viewWith (Just package) (Just own) (keyBundle strangerKey))
    it
        "keeps the identifiers of the two files apart though they give them the same blank node label"
        $ withTempDir "names"
        $ \dir -> do
            let shared d = d{declaredNode = Just "shared"}
            package <- packageOf dir [shared (named "theirs" fixedKey)]
            own <-
                ownFile
                    dir
                    [Described (shared (named "ours" strangerKey))]
            let transaction =
                    targetOf
                        noReferences
                        [ keyOutputOf fixedKey 1_000_000
                        , keyOutputOf strangerKey 2_000_000
                        ]
                view =
                    viewWith (Just package) (Just own) $
                        signedBy
                            [addressText (addressOf thirdKey)]
                            (v1Bundle [transaction])
            view
                `shouldContain` [ outputRow 0 (address fixedKey) "(theirs)" 1_000_000
                                , outputRow
                                    1
                                    (address strangerKey)
                                    "(ours [mine])"
                                    2_000_000
                                ]
    it "does not take the mark from the words of a label" $
        withTempDir "names" $ \dir -> do
            package <- packageOf dir [named "vault [local]" fixedKey]
            own <- ownFile dir [Described (named "ours" strangerKey)]
            let transaction =
                    targetOf
                        noReferences
                        [ keyOutputOf fixedKey 1_000_000
                        , keyOutputOf strangerKey 2_000_000
                        ]
                view =
                    viewWith (Just package) (Just own) $
                        signedBy
                            [addressText (addressOf thirdKey)]
                            (v1Bundle [transaction])
            view
                `shouldContain` [ outputRow
                                    0
                                    (address fixedKey)
                                    "(vault (local))"
                                    1_000_000
                                , outputRow
                                    1
                                    (address strangerKey)
                                    "(ours [mine])"
                                    2_000_000
                                ]
    forM_
        [ ("vault [mine]", Just "vault (mine)")
        , ("vault [local]", Just "vault (local)")
        , ("vault [bundle signer 1]", Just "vault (bundle signer 1)")
        , ("[mine]", Just "(mine)")
        , ("]odd[", Just ")odd(")
        , ("a\tb", Just "a b")
        , ("x\8238y", Just "x y")
        , ("   ", Nothing)
        , ("\1\2", Nothing)
        , ("\8203", Nothing)
        ]
        $ \(label, shown) ->
            it ("shows the label " <> show label <> " with no mark of its own") $
                withTempDir "names" $ \dir -> do
                    package <- packageOf dir [named label strangerKey]
                    createDirectory (dir </> "empty")
                    empty <- packageOf (dir </> "empty") []
                    own <- ownFile dir [Described (named label strangerKey)]
                    let theirs =
                            viewWith (Just package) Nothing (keyBundle strangerKey)
                        ours =
                            viewWith (Just empty) (Just own) (keyBundle strangerKey)
                    namesEverywhere strangerKey (fromMaybe "unnamed" shown) theirs
                    namesEverywhere
                        strangerKey
                        (maybe "unnamed" (<> " [mine]") shown)
                        ours
                    personRows theirs
                        `shouldSatisfy` (not . any ("[mine]" `isInfixOf`) . drop 3)

-- * A label that is an address

addressesAsLabels :: Spec
addressesAsLabels = describe "a label that is an address" $ do
    let addressLabel key = named (addressText (addressOf key)) strangerKey
        says name package own = withTempDir "names" $ \dir -> do
            declaring <- packageOf dir package
            file <- ownFile dir (map Described own)
            namesEverywhere strangerKey name $
                viewWith (Just declaring) (Just file) (keyBundle strangerKey)
    it "is no name: an own keys file that has no other gives [mine] alone" $
        says "[mine]" [] [addressLabel strangerKey]
    it "is no name: a package that has no other leaves the key unnamed" $
        says "unnamed" [addressLabel strangerKey] []
    it "leaves the other names as they are" $
        says
            "carol, me [mine]"
            [named "carol" strangerKey, addressLabel strangerKey]
            [named "me" strangerKey, addressLabel strangerKey]
    it "follows the package's names with [mine] alone" $
        says
            "carol, [mine]"
            [named "carol" strangerKey]
            [addressLabel strangerKey]
    it "is a name when it is another key's address" $
        says (address thirdKey <> " [mine]") [] [addressLabel thirdKey]

-- * Names come from the two files only

onlyTheTwoFiles :: Spec
onlyTheTwoFiles =
    it "takes no name from the metadata, the effects or the command" $
        withTempDir "names" $ \dir -> do
            package <- packageOf dir []
            let claim = "alice is " <> T.pack (address strangerKey)
                transaction =
                    targetOf noReferences [keyOutputOf strangerKey 2_000_000]
                claiming =
                    transaction
                        & withMetadata [(674, List [S claim, S "alice"])]
                signed =
                    signedBy [addressText (addressOf strangerKey)]
                plain = signed (v1Bundle [transaction])
                claimed =
                    (signed (bundleWithEffects [claim] [claiming]))
                        { bundleCommand = claim
                        }
            forM_ [Nothing, Just package] $ \rules -> do
                let view = viewWith rules Nothing claimed
                    names v =
                        [ line
                        | line <- v
                        , any
                            (`isPrefixOf` line)
                            ["  1: ", "  output 0: ", "    +"]
                        ]
                names view `shouldSatisfy` (not . null)
                names view `shouldBe` names (viewWith rules Nothing plain)
                view
                    `shouldContain` [ outputRow
                                        0
                                        (address strangerKey)
                                        "(unnamed) [bundle signer 1]"
                                        2_000_000
                                    ]
                personRows view
                    `shouldSatisfy` (not . any ("(alice" `isInfixOf`))

-- * The names line and the signer list

signerList :: Spec
signerList = describe "the head of the view" $ do
    it
        "says, after the rule set and local overlay lines, where names come from"
        $ withTempDir "names"
        $ \dir -> do
            package <- packageOf dir []
            own <- ownFile dir [Described (named "me" strangerKey)]
            let bundle = keyBundle strangerKey
                at i view = take 1 (drop i view)
            at 3 (viewWith Nothing Nothing bundle) `shouldBe` [noNamesLine]
            at 3 (viewWith (Just package) Nothing bundle) `shouldBe` [namesLine]
            let view = viewWith (Just package) (Just own) bundle
            at 3 view `shouldSatisfy` all ("local overlay: " `isPrefixOf`)
            at 4 view `shouldBe` [namesLine]
    it
        "lists the bundle's signers once, before the transactions, in the order of the file"
        $ do
            let transaction n =
                    targetOf noReferences [keyOutputOf thirdKey n]
                view =
                    viewWith Nothing Nothing $
                        signedBy
                            (map (addressText . addressOf) [strangerKey, fixedKey])
                            (v1Bundle [transaction 1, transaction 2])
                block =
                    [ "bundle signers listed: 2"
                    , "  1: " <> address strangerKey <> " (unnamed)"
                    , "  2: " <> address fixedKey <> " (unnamed)"
                    ]
                (head', transactions) =
                    break ("transaction " `isPrefixOf`) view
            head' `shouldSatisfy` (block `isInfixOf`)
            transactions `shouldSatisfy` (not . null)
            filter ("bundle signers listed" `isInfixOf`) view
                `shouldBe` take 1 block
    it "pairs each required signer with every place it has in the list" $ do
        let transaction =
                targetOf noReferences [keyOutputOf fixedKey 1_000_000]
                    & withRequiredSigners
                        (map keyHashBytes [fixedKey, strangerKey, thirdKey])
            view =
                viewWith Nothing Nothing $
                    signedBy
                        ( map
                            addressText
                            [ scriptAddress (keyHashBytes thirdKey)
                            , addressOf strangerKey
                            , addressOf fixedKey
                            , addressOf fixedKey
                            ]
                        )
                        (v1Bundle [transaction])
        forM_
            [ (fixedKey, "[bundle signer 3, 4]")
            , (strangerKey, "[bundle signer 2]")
            , (thirdKey, "[not in the bundle's signer list]")
            ]
            $ \(key, mark) ->
                view
                    `shouldContain` ["    " <> keyHex key <> " (unnamed) " <> mark]

-- * The same owner

sameOwner :: Spec
sameOwner =
    it
        "marks every address whose payment key is a listed one, and no script or stake credential of the same bytes"
        $ do
            let keyCredentialOf key =
                    KeyHashObj (coerceKeyRole (requiredHashOf key))
                paying :: Addr -> Integer -> TxOut ConwayEra
                paying to lovelace =
                    mkBasicTxOut to (MaryValue (Coin lovelace) mempty)
                baseOfFixed =
                    baseAddress (addressOf fixedKey) (keyCredentialOf strangerKey)
                baseOfThird =
                    baseAddress (addressOf thirdKey) (keyCredentialOf fixedKey)
                sameBytes = scriptAddress (keyHashBytes fixedKey)
                stakeOnly =
                    baseAddress (addressOf strangerKey) (keyCredentialOf fixedKey)
                account = accountOf (keyCredentialOf fixedKey)
                transaction =
                    targetOf
                        noReferences
                        [ paying baseOfFixed 1_000_000
                        , paying (addressOf thirdKey) 2_000_000
                        , paying sameBytes 3_000_000
                        , paying stakeOnly 4_000_000
                        ]
                        & withWithdrawals [(account, 5_000_000)]
                view =
                    viewWith Nothing Nothing $
                        signedBy
                            ( map
                                (T.pack . spelled)
                                [ addressOf fixedKey
                                , baseOfThird
                                , scriptAddress (keyHashBytes strangerKey)
                                ]
                            )
                            (v1Bundle [transaction])
            view
                `shouldContain` [ outputRow
                                    0
                                    (spelled baseOfFixed)
                                    "(unnamed) [bundle signer 1]"
                                    1_000_000
                                , outputRow
                                    1
                                    (address thirdKey)
                                    "(unnamed) [bundle signer 2]"
                                    2_000_000
                                , outputRow 2 (spelled sameBytes) "(unnamed)" 3_000_000
                                , outputRow 3 (spelled stakeOnly) "(unnamed)" 4_000_000
                                ]
            view
                `shouldContain` [ "    "
                                    <> T.unpack (accountBech32 account)
                                    <> " (unnamed) "
                                    <> adaFigure 5_000_000
                                    <> " ADA"
                                ]

-- * Reference inputs

referenceInputs :: Spec
referenceInputs =
    it "says of the reference inputs that they are read and not spent" $ do
        let (transaction, producer) = aboutKey strangerKey
            view =
                viewWith Nothing Nothing (v2Bundle [transaction] [producer])
        view `shouldContain` ["  reference inputs: 1 (read, not spent)"]
        viewWith Nothing Nothing (v1Bundle [plainTx])
            `shouldContain` ["  reference inputs: none"]

-- * The line that names the signer

-- | A stage whose bundle lists the fixed key, then the stranger's.
withTwoSigners
    :: SignKeyDSIGN Ed25519DSIGN -> (FilePath -> IO a) -> IO a
withTwoSigners key action = withTempDir "names" $ \dir -> do
    BS.writeFile (dir </> "bundle.json")
        . encodeBundle
        . signedBy (map (addressText . addressOf) [fixedKey, strangerKey])
        $ v1Bundle [plainTx]
    writeVaultOf (dir </> "fixed.age") key
    BS.writeFile (dir </> "fixed.skey") (skeyEnvelope key)
    action dir

signingLine :: Spec
signingLine = describe "the signing key's entry" $ do
    let vault dir =
            ["--signing-key-vault", dir </> "fixed.age", "--passphrase-fd", "3"]
        unopened key = withTwoSigners key $ \dir -> do
            run <-
                cwtWith
                    []
                    "/dev/null"
                    [ "sign"
                    , dir </> "bundle.json"
                    , "--signing-key-vault"
                    , dir </> "fixed.age"
                    , "--passphrase-fd"
                    , "900"
                    ]
            runExit run `shouldBe` ExitFailure 25
            -- each run has a directory of its own, which the block names
            pure (T.unpack (T.replace (T.pack dir) "@DIR@" (T.pack (runErr run))))
        signingWith = ("cwt: signing with" `isPrefixOf`)
    it "says nothing of it before the passphrase" $ do
        first <- unopened fixedKey
        second <- unopened strangerKey
        lines first `shouldSatisfy` any ("bundle signers listed" `isPrefixOf`)
        lines first `shouldSatisfy` elem "before you sign:"
        first `shouldBe` second
    forM_ [(fixedKey, "1"), (strangerKey, "2")] $ \(key, place) ->
        it
            ( "says on the line that names the signer that it is bundle signer "
                <> place
            )
            $ withTwoSigners key
            $ \dir -> do
                run <- signWith [] dir (vault dir) []
                runExit run `shouldBe` ExitSuccess
                filter signingWith (lines (runErr run))
                    `shouldBe` [ "cwt: signing with vault "
                                    <> dir
                                    </> "fixed.age"
                                        <> ", no identity, bundle signer "
                                        <> place
                               ]
    it "says it of a key file too" $
        withTwoSigners strangerKey $ \dir -> do
            run <- signWith [] dir (keyFileArgs dir) []
            runExit run `shouldBe` ExitSuccess
            filter signingWith (lines (runErr run))
                `shouldBe` [ "cwt: signing with key file "
                                <> dir
                                </> "fixed.skey"
                                    <> ", bundle signer 2"
                           ]

-- * The recorded views of the treasury and vendor bundles

fixtures :: FilePath
fixtures = "test" </> "fixtures" </> "signer-view"

-- | The payment key hash of the n-th address the bundle file lists.
listedKey :: FilePath -> Int -> IO (ByteString, Text)
listedKey file n = do
    raw <- BS.readFile file
    bundle <- either (fail . show) pure (decodeBundle raw)
    listed <- case drop (n - 1) (NonEmpty.toList (bundleSigners bundle)) of
        a : _ -> pure a
        [] -> fail "the bundle lists fewer signers"
    (_, part) <- either (fail . show) pure (Bech32.decodeLenient listed)
    bytes <-
        maybe (fail "not bytes") pure (Bech32.dataPartToBytes part)
    pure (BS.take 28 (BS.drop 1 bytes), listed)

-- | @cwt sign@ on a recorded bundle, stopped at the passphrase.
recordedRun :: FilePath -> [String] -> IO Run
recordedRun bundle more = withTempDir "names" $ \dir -> do
    let vault = dir </> "stage.age"
    writeVaultOf vault fixedKey
    cwtWith
        []
        "/dev/null"
        ( [ "sign"
          , bundle
          , "--signing-key-vault"
          , vault
          , "--network-magic"
          , treasuryMagic
          , "--passphrase-fd"
          , "900"
          ]
            <> more
        )

recordedViews :: Spec
recordedViews = describe "the recorded views of the treasury and vendor bundles" $ do
    let vendorBundle = fixtures </> "vendor-bundle.json"
        check view golden = do
            run <- view
            runExit run `shouldBe` ExitFailure 25
            expected <- readUtf8 (fixtures </> golden)
            asBefore (runErr run) `shouldReturn` expected
            namedIdentifiers (lines (runErr run)) `shouldSatisfy` (not . null)
            bareIdentifiers (lines (runErr run)) `shouldBe` []
        ownKeys file bundle place = do
            (hash, listed) <- listedKey bundle place
            written <- BS.readFile (fixtures </> file)
            expected <- entitiesOf written
            entitiesOf (TE.encodeUtf8 (T.pack (payerOverlay hash listed)))
                `shouldReturn` expected
            pure (fixtures </> file)
    it "shows the treasury bundle" $
        check treasuryRun "treasury-view.golden.txt"
    it
        "shows the treasury bundle with the own keys file of its third signer"
        $ do
            own <- ownKeys "treasury-own.ttl" treasuryBundleFile 3
            check
                ( recordedRun
                    treasuryBundleFile
                    ["--rules", treasuryRulesDirectory, "--local-overlay", own]
                )
                "treasury-own-view.golden.txt"
    it "shows the vendor bundle" $
        check (recordedRun vendorBundle []) "vendor-view.golden.txt"
    it
        "shows the vendor bundle with the own keys file of its first signer"
        $ do
            own <- ownKeys "vendor-own.ttl" vendorBundle 1
            withTempDir "names" $ \dir -> do
                package <- inertPackage dir
                check
                    ( recordedRun
                        vendorBundle
                        ["--rules", package, "--local-overlay", own]
                    )
                    "vendor-own-view.golden.txt"
