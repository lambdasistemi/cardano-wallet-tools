{- |
Module      : Cardano.Wallet.Tools.Wallet.SendHoldingsSpec
Description : a refusal as short says where the wallet's ada is
License     : Apache-2.0

An address can hold ada that @send@ does not spend: outputs that carry a
reference script or a datum are left alone, at any amount. A person who
reads the balance of the address at a provider cannot tell why a payment
they can see the ada for is refused as short. These specs state what the
refusal itself must say, through the real command against the fake chain
of the test suite:

* the wallet's ada and output count in each group, one line per group
  that has an output, and the total at the address;
* the total @send@ can spend, and that the rest is left alone;
* every figure the exact sum of its group.

What a spec expects is taken from the outputs it puts on the chain: each
output is built as one kind, and the group of a kind is written down
here, by hand, from the rule of the issue. The figures are sums of the
lovelace each output was given.

Each judgement is also handed the run of a wallet in which one output
sits in another group, and the lines that differ must be the lines of the
two groups involved: a judgement that cannot fail proves nothing.
-}
module Cardano.Wallet.Tools.Wallet.SendHoldingsSpec (spec) where

import Cardano.Ledger.Api.Tx.Body (inputsTxBodyL)
import Cardano.Ledger.Api.Tx.Out (TxOut)
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.TxIn (TxIn)
import Control.Monad (forM_)
import Data.List (isInfixOf)
import Data.Set qualified as Set
import Data.Text qualified as T
import Lens.Micro ((^.))
import Support.Carriers
    ( withDatumHash
    , withInlineDatum
    , withNativeScript
    , withPlutusScript
    )
import Support.Chain (FakeSetup (..))
import Support.Payment
    ( maryValue
    , outputAt
    , payee
    , renderAddress
    , walletAddress
    , walletOutput
    )
import Support.Send
import System.Directory (doesPathExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SendHoldings: a shortfall says where the wallet's ada is"
        $ do
            theStoryWallet
            everyShortfallSaysIt
            groupsWithoutAnOutputAreNotPrinted
            figuresAreExact
            spendableIsWhatTheSelectionTakes
            otherRunsDoNotSayIt
            theDocumentationShowsIt
            theJudgementsCanFail

-- | The four groups of the wallet's outputs, in the order they are said.
data Group = Plain | WithTokens | WithScript | WithDatum
    deriving (Eq, Ord, Enum, Bounded, Show)

-- | What an output of the wallet is made as.
data Kind
    = PlainOut
    | TokenOut [((Int, Int), Integer)]
    | NativeScriptOut
    | PlutusScriptOut
    | InlineDatumOut
    | DatumHashOut
    | TokenAndScriptOut
    | TokenAndDatumOut
    | ScriptAndDatumOut
    deriving (Eq, Show)

{- | The group of a kind, written by hand from the rule: an output that
carries a reference script is in the script group whatever else it
holds, one that carries a datum and no script is in the datum group
whatever else it holds, and of the rest, one holding tokens is in the
token group.
-}
groupOf :: Kind -> Group
groupOf = \case
    PlainOut -> Plain
    TokenOut _ -> WithTokens
    NativeScriptOut -> WithScript
    PlutusScriptOut -> WithScript
    TokenAndScriptOut -> WithScript
    ScriptAndDatumOut -> WithScript
    InlineDatumOut -> WithDatum
    DatumHashOut -> WithDatum
    TokenAndDatumOut -> WithDatum

-- | An output of a kind holding the ada given.
outputOf :: Kind -> Integer -> TxOut ConwayEra
outputOf kind ada = case kind of
    PlainOut -> walletOutput (maryValue ada [])
    TokenOut ts -> walletOutput (maryValue ada ts)
    NativeScriptOut -> withNativeScript (walletOutput (maryValue ada []))
    PlutusScriptOut -> withPlutusScript (walletOutput (maryValue ada []))
    InlineDatumOut -> withInlineDatum (walletOutput (maryValue ada []))
    DatumHashOut -> withDatumHash (walletOutput (maryValue ada []))
    TokenAndScriptOut ->
        withNativeScript (walletOutput (maryValue ada tokensHeld))
    TokenAndDatumOut ->
        withInlineDatum (walletOutput (maryValue ada tokensHeld))
    ScriptAndDatumOut ->
        withDatumHash (withPlutusScript (walletOutput (maryValue ada [])))

tokensHeld :: [((Int, Int), Integer)]
tokensHeld = [((2, 2), 5)]

-- | A wallet: the kind and the lovelace of each output.
type Wallet = [(Kind, Integer)]

{- | A wallet of outputs of every group, several in each but one: the
amounts are such that no two groups share a figure and no sum of
a group is an amount of an output.

* plain: 40, 15.1 and 4 ada, 59.1 in three outputs;
* holding tokens: 1.3 and 1 ada, 2.3 in two outputs;
* carrying a reference script: 300, 100, 40 and 20.8 ada, 460.8 in four
  (a native script, a Plutus script, a script and tokens, a script and
  a datum hash);
* carrying a datum and no script: 1.5, 3.2 and 1 ada, 5.7 in three
  (inline, hashed, and with tokens).
-}
storyWallet :: Wallet
storyWallet =
    [ (PlainOut, 40000000)
    , (NativeScriptOut, 300000000)
    , (PlainOut, 15100000)
    , (TokenOut [((0, 0), 10)], 1300000)
    , (PlutusScriptOut, 100000000)
    , (InlineDatumOut, 1500000)
    , (PlainOut, 4000000)
    , (TokenAndScriptOut, 40000000)
    , (TokenOut [((1, 1), 7)], 1000000)
    , (DatumHashOut, 3200000)
    , (ScriptAndDatumOut, 20800000)
    , (TokenAndDatumOut, 1000000)
    ]

outputsOf :: Wallet -> [(TxIn, TxOut ConwayEra)]
outputsOf wallet =
    [(outputAt i, outputOf k a) | (i, (k, a)) <- zip [0 ..] wallet]

withWallet :: Wallet -> (World -> IO a) -> IO a
withWallet wallet =
    withWorld [] $ \s ->
        s{fsAddressOutputs = [(walletBytes, outputsOf wallet)]}

-- | The lovelace of the outputs of a wallet in the groups given.
adaIn :: [Group] -> Wallet -> Integer
adaIn groups wallet = sum [a | (k, a) <- wallet, groupOf k `elem` groups]

countIn :: Group -> Wallet -> Int
countIn g wallet = length [() | (k, _) <- wallet, groupOf k == g]

groupName :: Group -> String
groupName = \case
    Plain -> "plain outputs"
    WithTokens -> "outputs holding tokens"
    WithScript -> "outputs carrying a reference script"
    WithDatum -> "outputs carrying a datum and no reference script"

outputsText :: Int -> String
outputsText n
    | n == 1 = "1 output"
    | otherwise = show n <> " outputs"

{- | The lines a refusal as short must give after its own line, as the
wallet's outputs imply: the holdings of the address, one line for each
group that has an output, and what @send@ can spend.
-}
holdingsBlock :: Wallet -> [String]
holdingsBlock wallet =
    [ "the wallet holds "
        <> adaText (sum (map snd wallet))
        <> " in "
        <> outputsText (length wallet)
        <> if null present then "" else ":"
    ]
        <> [drop (length label) (groupLine wallet g) | g <- present]
        <> [ "send can spend "
                <> adaText (adaIn [Plain, WithTokens] wallet)
                <> ", in the plain outputs and the outputs holding tokens; it leaves alone the outputs carrying a reference script or a datum"
           ]
  where
    present = [g | g <- [minBound .. maxBound], countIn g wallet > 0]

-- | The line of a group in the lines of a refusal, with the label.
groupLine :: Wallet -> Group -> String
groupLine wallet g =
    label
        <> "  "
        <> groupName g
        <> ": "
        <> adaText (adaIn [g] wallet)
        <> " in "
        <> outputsText (countIn g wallet)

{- | What the command would print for a refusal as short were it to give the
lines: its own line, with an amount, and the lines of the wallet.
-}
cannedRefusal :: Wallet -> String
cannedRefusal wallet =
    unlines $
        (label <> "the wallet cannot cover the payment: short by 1 ada")
            : map (label <>) (holdingsBlock wallet)

{- | The lines a shortfall prints, from the refusal's own line on; the lines
before it (the key the run signs with) are the run's, not the shortfall's.
-}
shortfallLines :: String -> [String]
shortfallLines =
    dropWhile (not . isInfixOf "the wallet cannot cover the payment")
        . lines

{- | Whether a page shows a shortfall: the refusal with the amount short,
and every line after it, as the command prints them.
-}
pageShows :: [String] -> T.Text -> Bool
pageShows shown section = case shown of
    refusal : _ ->
        "short by" `isInfixOf` refusal
            && T.pack (unlines shown) `T.isInfixOf` section
    [] -> False

-- | How the command starts its lines on standard error.
label :: String
label = "cwt: "

-- | A fault found in a run: a line that differs, or the number of lines.
data Problem
    = Differs String String
    | LineCount Int Int
    deriving (Eq, Show)

{- | The lines of standard error after the refusal's own line, judged
against the lines the wallet implies.
-}
holdingsProblems :: Wallet -> String -> [Problem]
holdingsProblems wallet err =
    [Differs e s | (e, s) <- zip expected seen, e /= s]
        <> [ LineCount (length expected) (length seen)
           | length expected /= length seen
           ]
  where
    expected = map (label <>) (holdingsBlock wallet)
    seen =
        drop 1 $
            dropWhile
                (not . isInfixOf "the wallet cannot cover the payment")
                (lines err)

-- | A payment no wallet of the specs can cover.
tooMuch :: [Ask]
tooMuch = [ask payee 1000000000000 []]

{- | Run a payment that is refused as short: status 27, nothing on
standard output, nothing sent. Standard error is returned.
-}
refusedShort :: World -> [Ask] -> IO String
refusedShort world asks = do
    (code, out, err) <-
        runTree world (sendLine world (map recipientText asks) ["--yes"])
    (code, out) `shouldBe` (ExitFailure 27, "")
    submissions world `shouldReturn` []
    pure err

theStoryWallet :: Spec
theStoryWallet =
    describe "a wallet holding outputs of every group" $ do
        it "the refusal gives the ada and the count of each group" $
            withWallet storyWallet $ \world -> do
                err <- refusedShort world tooMuch
                holdingsProblems storyWallet err `shouldBe` []
        it "the figures are the ones of the story: 59.1, 2.3, 460.8, 5.7" $
            withWallet storyWallet $ \world -> do
                err <- refusedShort world tooMuch
                let seen = lines err
                forM_
                    [ label
                        <> "the wallet holds 527.900000 ada in 12 outputs:"
                    , label <> "  plain outputs: 59.100000 ada in 3 outputs"
                    , label
                        <> "  outputs holding tokens: 2.300000 ada in 2 outputs"
                    , label
                        <> "  outputs carrying a reference script: 460.800000 ada in 4 outputs"
                    , label
                        <> "  outputs carrying a datum and no reference script: 5.700000 ada in 3 outputs"
                    , label
                        <> "send can spend 61.400000 ada, in the plain outputs and the outputs holding tokens; it leaves alone the outputs carrying a reference script or a datum"
                    ]
                    (\line -> seen `shouldContain` [line])

everyShortfallSaysIt :: Spec
everyShortfallSaysIt =
    describe "every refusal as short says it" $ do
        it "short of a token the wallet holds" $
            withWallet storyWallet $ \world -> do
                -- the wallet holds ten of the first token
                err <- refusedShort world [ask payee 5000000 [((0, 0), 14)]]
                err `shouldSatisfy` isInfixOf "short by 4 of"
                holdingsProblems storyWallet err `shouldBe` []
        it "a token held only where send does not look" $
            withWallet storyWallet $ \world -> do
                -- the fifth token is held by outputs that carry a script or a datum
                err <- refusedShort world [ask payee 5000000 [((2, 2), 1)]]
                err `shouldSatisfy` isInfixOf "the wallet holds none of"
                holdingsProblems storyWallet err `shouldBe` []
        it "a payment written as a bundle for an external signer" $
            withWallet storyWallet $ \world -> do
                let file = worldDirectory world </> "short.bundle"
                (code, out, err) <-
                    runTree
                        world
                        ( ["send"]
                            <> concat
                                [["--to", recipientText a] | a <- tooMuch]
                            <> ["--bundle", file, "--from", walletText]
                            <> providerArguments
                            <> ["--yes"]
                        )
                (code, out) `shouldBe` (ExitFailure 27, "")
                holdingsProblems storyWallet err `shouldBe` []
                doesPathExist file `shouldReturn` False
  where
    walletText = T.unpack (renderAddress walletAddress)

groupsWithoutAnOutputAreNotPrinted :: Spec
groupsWithoutAnOutputAreNotPrinted =
    describe "a group with no output is not printed" $ do
        forM_
            [ ("a wallet of plain outputs only", [(PlainOut, 4000000)])
            ,
                ( "a wallet whose only output carries a datum"
                , [(InlineDatumOut, 7000000)]
                )
            , ("a wallet of nothing", [])
            ,
                ( "a wallet of plain outputs and one carrying a script"
                , [(PlainOut, 1000000), (PlainOut, 2000000), (NativeScriptOut, 9000000)]
                )
            ]
            $ \(name, wallet) ->
                it name $ withWallet wallet $ \world -> do
                    err <- refusedShort world tooMuch
                    holdingsProblems wallet err `shouldBe` []
                    forM_ [minBound .. maxBound] $ \g ->
                        ((label <> "  " <> groupName g <> ":") `isInfixOf` err)
                            `shouldBe` (countIn g wallet > 0)
        it "the count of one output is said in the singular" $
            withWallet [(InlineDatumOut, 7000000)] $ \world -> do
                err <- refusedShort world tooMuch
                lines err
                    `shouldContain` [ label
                                        <> "  outputs carrying a datum and no reference script: 7.000000 ada in 1 output"
                                    ]

{- | The test fails when one output moves between groups: the run of a
wallet with an output of another kind, judged against the figures of the
wallet before, differs on the lines of the two groups; and the other way.
-}
figuresAreExact :: Spec
figuresAreExact =
    describe
        "an output moved to another group changes the figures of both"
        $ forM_ moves
        $ \(name, index, kind, from, to) -> do
            let moved = replaceKind index kind storyWallet
                checks differing differingBack = do
                    differing `shouldContain` [groupLine storyWallet from]
                    differing `shouldContain` [groupLine storyWallet to]
                    differingBack `shouldContain` [groupLine moved from]
                    differingBack `shouldContain` [groupLine moved to]
                differences a b = [e | Differs e _ <- holdingsProblems a b]
            it (name <> ": the command's lines") $ do
                groupOf (fst (storyWallet !! index)) `shouldBe` from
                groupOf kind `shouldBe` to
                original <- run storyWallet
                afterMove <- run moved
                holdingsProblems storyWallet original `shouldBe` []
                holdingsProblems moved afterMove `shouldBe` []
                checks
                    (differences storyWallet afterMove)
                    (differences moved original)
            it (name <> ": the judgement alone") $
                checks
                    (differences storyWallet (cannedRefusal moved))
                    (differences moved (cannedRefusal storyWallet))
  where
    run wallet = withWallet wallet (`refusedShort` tooMuch)
    replaceKind i kind wallet =
        [ if j == i then (kind, a) else (k, a)
        | (j, (k, a)) <- zip [0 :: Int ..] wallet
        ]
    moves =
        [
            ( "a plain output carrying a datum hash instead"
            , 6
            , DatumHashOut
            , Plain
            , WithDatum
            )
        ,
            ( "an output holding tokens, plain instead"
            , 8
            , PlainOut
            , WithTokens
            , Plain
            )
        ,
            ( "an output carrying a script and a datum hash, a datum alone instead"
            , 10
            , InlineDatumOut
            , WithScript
            , WithDatum
            )
        ,
            ( "an output carrying a datum hash, a native script instead"
            , 9
            , NativeScriptOut
            , WithDatum
            , WithScript
            )
        ]

{- | What the message calls spendable is what the selection takes: a
payment the spendable outputs cover is paid from them and from nothing
else, with exactly the ada the message gave, and a payment of more than
they hold is refused whatever the other outputs hold.
-}
spendableIsWhatTheSelectionTakes :: Spec
spendableIsWhatTheSelectionTakes =
    describe "the total send can spend is what the selection may take" $ do
        let wallet =
                [ (NativeScriptOut, 500000000)
                , (PlainOut, 60000000)
                , (DatumHashOut, 500000000)
                , (TokenOut [((0, 0), 10)], 10000000)
                ]
            spendableRefs = [outputAt 1, outputAt 3]
        it "a payment only the whole of it covers takes all of it and no more" $
            withWallet wallet $ \world -> do
                (code, _, _) <-
                    runTree
                        world
                        ( sendLine
                            world
                            [recipientText (ask payee 64000000 [])]
                            ["--yes"]
                        )
                code `shouldBe` ExitSuccess
                bodies <- sentTransactions world
                [Set.toList (b ^. inputsTxBodyL) | b <- bodies]
                    `shouldBe` [spendableRefs]
        it "a payment of more than that is refused, and the message names it" $
            withWallet wallet $ \world -> do
                err <- refusedShort world [ask payee 600000000 []]
                err
                    `shouldSatisfy` isInfixOf
                        (label <> "send can spend " <> adaText 70000000 <> ",")
        it "the wallet of the control has the figure the story gave" $
            withWallet wallet $ \world -> do
                err <- refusedShort world tooMuch
                holdingsProblems wallet err `shouldBe` []

{- | No other run says it: the refusals that are not a shortfall, and a
payment that goes through, print no holdings.
-}
otherRunsDoNotSayIt :: Spec
otherRunsDoNotSayIt =
    describe "no other refusal and no success output changes" $ do
        it "a payment the wallet covers prints no holdings" $
            withWallet storyWallet $ \world -> do
                (code, _, err) <-
                    runTree
                        world
                        ( sendLine
                            world
                            [recipientText (ask payee 5000000 [])]
                            ["--yes"]
                        )
                code `shouldBe` ExitSuccess
                err `shouldSatisfy` (not . isInfixOf "the wallet holds")
                err `shouldSatisfy` (not . isInfixOf "send can spend")
        it "a recipient of another network is refused without them" $
            withWallet storyWallet $ \world -> do
                (code, out, err) <-
                    runTree
                        world
                        ( sendLine
                            world
                            [mainnetAddress <> " 5 ada"]
                            ["--yes"]
                        )
                (code, out) `shouldBe` (ExitFailure 27, "")
                err `shouldSatisfy` isInfixOf "the networks differ"
                err `shouldSatisfy` (not . isInfixOf "the wallet holds")
        it "a recipient that cannot be read is refused without them" $
            withWallet storyWallet $ \world -> do
                (code, out, err) <-
                    runTree world (sendLine world ["nobody"] ["--yes"])
                (code, out) `shouldBe` (ExitFailure 27, "")
                err `shouldSatisfy` isInfixOf "cannot read the recipient"
                err `shouldSatisfy` (not . isInfixOf "the wallet holds")

{- | The page shows a shortfall with the lines, the very lines the command
prints for the wallet of the story, and says why the balance at a
provider is more.
-}
theDocumentationShowsIt :: Spec
theDocumentationShowsIt =
    describe "docs/wallet.md" $ do
        page <- runIO (T.pack <$> readFile "docs/wallet.md")
        let section = sendSection page
        it "shows a shortfall as the command prints it, refusal and lines" $
            withWallet storyWallet $ \world -> do
                err <- refusedShort world tooMuch
                concat (take 1 (shortfallLines err))
                    `shouldSatisfy` isInfixOf "short by"
                section `shouldSatisfy` pageShows (shortfallLines err)
        it "says the balance at a provider includes what send leaves alone" $
            section `shouldSatisfy` saysProviderBalance
        describe "the checks on the page can fail" $ do
            let shown = shortfallLines (cannedRefusal storyWallet)
                holdingsOnly = drop 1 shown
                inPage body = "## `cwt send`\n\n" <> T.pack body
            it "pass a page with the whole shortfall" $
                inPage (unlines shown) `shouldSatisfy` pageShows shown
            it "fail a page with the lines of the wallet and no refusal" $
                inPage (unlines holdingsOnly)
                    `shouldSatisfy` not . pageShows shown
            it "fail a page with the refusal and no lines of the wallet" $
                inPage (unlines (take 1 shown))
                    `shouldSatisfy` not . pageShows shown
            it "fail a page with one line of the wallet off by a lovelace" $ do
                let honest = groupLine storyWallet Plain
                    off = label <> "  plain outputs: 59.100001 ada in 3 outputs"
                    altered = map (\l -> if l == honest then off else l) shown
                -- the page differs from the honest one on that line alone
                length altered `shouldBe` length shown
                [(h, l) | (h, l) <- zip shown altered, h /= l]
                    `shouldBe` [(honest, off)]
                inPage (unlines altered) `shouldSatisfy` not . pageShows shown
            it "fail a shortfall that is nothing at all" $
                inPage "" `shouldSatisfy` not . pageShows []
            it "fail a page without the sentence on the provider's balance" $
                inPage (unlines shown) `shouldSatisfy` not . saysProviderBalance
  where
    sendSection page =
        fst
            ( T.breakOn
                "\n## "
                (T.drop 1 (snd (T.breakOn "\n## `cwt send`" page)))
            )
    saysProviderBalance section =
        "The balance a provider shows for the address includes the outputs `send` leaves alone"
            `T.isInfixOf` T.unwords (T.words section)

{- | Each judgement is handed wrong output that differs from the right one
by one fault, and must report that fault and no other.
-}
theJudgementsCanFail :: Spec
theJudgementsCanFail =
    describe "the judgement refuses wrong output, one fault at a time" $ do
        let good =
                unlines
                    ( [ label <> "the wallet cannot cover the payment: short by 1.000000 ada"
                      ]
                        <> map (label <>) (holdingsBlock storyWallet)
                    )
            plainLine =
                label <> "  plain outputs: 59.100000 ada in 3 outputs"
            changed old new = unlines . map (\l -> if l == old then new else l) . lines
        it "accepts the right lines" $
            holdingsProblems storyWallet good `shouldBe` []
        it "reports a group figure one lovelace off, alone" $
            holdingsProblems
                storyWallet
                ( changed
                    plainLine
                    (label <> "  plain outputs: 59.100001 ada in 3 outputs")
                    good
                )
                `shouldBe` [ Differs
                                plainLine
                                (label <> "  plain outputs: 59.100001 ada in 3 outputs")
                           ]
        it "reports a group count one off, alone" $
            holdingsProblems
                storyWallet
                ( changed
                    plainLine
                    (label <> "  plain outputs: 59.100000 ada in 4 outputs")
                    good
                )
                `shouldBe` [ Differs
                                plainLine
                                (label <> "  plain outputs: 59.100000 ada in 4 outputs")
                           ]
        it "reports a missing line" $
            holdingsProblems
                storyWallet
                (unlines (filter (/= plainLine) (lines good)))
                `shouldSatisfy` any isLineCount
        it "reports a line printed for a group with no output" $
            holdingsProblems
                storyWallet
                ( unlines
                    ( lines good
                        <> [ label
                                <> "  outputs carrying a datum and no reference script: 0.000000 ada in 0 outputs"
                           ]
                    )
                )
                `shouldSatisfy` any isLineCount
        it "reports no holdings at all" $
            holdingsProblems
                storyWallet
                (label <> "the wallet cannot cover the payment: short by 1 ada\n")
                `shouldSatisfy` any isLineCount
  where
    isLineCount = \case
        LineCount _ _ -> True
        _ -> False
