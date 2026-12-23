{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# OPTIONS_GHC -Wno-deprecations #-}

{- |
Module      : Cardano.Wallet.Tools.Ledger.SignViewRedeemerSpec
Description : The signer's view shows each redeemer with what it drives and its typed fields
License     : Apache-2.0

A redeemer line names what the redeemer drives, as the rest of the view
names it (the label an overlay gives the payment credential of a spent
input, a policy or the credential of a reward account), and, when the rule
set package has a blueprint for the script the ledger runs for that
purpose, shows its data by the names the blueprint gives its fields. A
redeemer the blueprint does not decode is shown raw with one line saying
so. With no rule set the lines are the ones the view always wrote.

Every transaction is built with the ledger. Each purpose drives two items
whose scripts differ, so a lookup that takes the wrong item, the wrong
purpose or the wrong index shows: the first item of a purpose carries a
label and no blueprint, the second a blueprint and no label (and a decoy
identifier of another kind carries the bytes of its script). What a line
says is derived from the decoded body, the overlay the specs write, the
titles the blueprint file carries and the oracle for plutus data of
"Support.SignView".
-}
module Cardano.Wallet.Tools.Ledger.SignViewRedeemerSpec (spec) where

import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Address
    ( AccountAddress (..)
    , AccountId (..)
    , Withdrawals (..)
    )
import Cardano.Ledger.Api.Tx (bodyTxL)
import Cardano.Ledger.Api.Tx.Body
    ( certsTxBodyL
    , inputsTxBodyL
    , mintTxBodyL
    , proposalProceduresTxBodyL
    , votingProceduresTxBodyL
    , withdrawalsTxBodyL
    )
import Cardano.Ledger.Api.Tx.Cert
    ( pattern RegPoolTxCert
    , pattern RetirePoolTxCert
    )
import Cardano.Ledger.BaseTypes (EpochNo (..), StrictMaybe (..))
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Conway.Governance
    ( GovAction (..)
    , ProposalProcedure (..)
    , Voter (..)
    , VotingProcedures (..)
    )
import Cardano.Ledger.Conway.TxCert
    ( ConwayDelegCert (..)
    , ConwayGovCert (..)
    , ConwayTxCert (..)
    , Delegatee (..)
    )
import Cardano.Ledger.Core (TxCert)
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Hashes (ScriptHash (..))
import Cardano.Ledger.Mary.Value (MultiAsset (..), PolicyID (..))
import Cardano.Ledger.TxIn (TxIn)
import Cardano.Tx.RuleSet (RuleSetPackage)
import Control.Monad (forM, forM_)
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.Function ((&))
import Data.List (isInfixOf, isPrefixOf, sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Word (Word8)
import Lens.Micro ((^.))
import PlutusCore.Data qualified as PLC
import Support.Ledger
import Support.Resolution (outRef, scriptOutputAt)
import Support.SignView
import Support.SignViewRedeemers
import Support.SignViewScripts
    ( accountBech32
    , accountOf
    , keyCredential
    , poolOf
    , poolRegistrationParams
    , scriptCredential
    , strictlyVisible
    , withCertificates
    , withWithdrawals
    )
import Support.Vault (withTempDir)
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec = describe "the signer's view shows each redeemer with what it drives" $ do
    orderAssumed
    withoutRules
    targetsNamed
    labelsOfTargets
    unresolvedSpends
    certificateKinds
    voterKinds
    fallbackToTheIndex
    typedFields
    mismatchedFields
    terminalSafe
    noRedeemers
    keriAdvance

-- * The items a transaction drives

-- | What a redeemer is for, one case a purpose.
data Role = Spends | Mints | Rewards | Certifies | Votes | Proposes
    deriving stock (Eq, Show, Enum, Bounded)

-- | The seed of the scripts a role drives: the first and the second item.
firstSeed, secondSeed :: Role -> Word8
firstSeed role = base role + 1
secondSeed role = base role + 2

base :: Role -> Word8
base = \case
    Spends -> 0xA0
    Mints -> 0xB0
    Rewards -> 0xC0
    Certifies -> 0xD0
    Votes -> 0xE0
    Proposes -> 0xF0

{- | One item a redeemer drives: the purpose and its index, the script the
ledger runs for it, what the view always called it and what it calls it
now (without the label an overlay gives).
-}
data Item = Item
    { itemRole :: Role
    , itemPurpose :: Purpose
    , itemScript :: ByteString
    , itemToday :: String
    , itemNamed :: String
    }

-- | The two transactions the outputs of which the target spends.
producer :: ConwayTx
producer =
    producerOf
        1
        [ scriptOutputAt (scriptBytes (firstSeed Spends)) 11_000_000
        , scriptOutputAt (scriptBytes (secondSeed Spends)) 12_000_000
        ]

-- | The references the target spends, the script of the output of each.
spent :: Map.Map TxIn ByteString
spent =
    Map.fromList
        [ (outRef producer 0, scriptBytes (firstSeed Spends))
        , (outRef producer 1, scriptBytes (secondSeed Spends))
        ]

-- | The delegation and the deregistration of a script credential.
delegation, deregistration :: Word8 -> TxCert ConwayEra
delegation seed =
    ConwayTxCertDeleg
        (ConwayDelegCert (scriptCredential seed) (DelegStake (poolOf 0x34)))
deregistration seed =
    ConwayTxCertDeleg
        (ConwayUnRegCert (scriptCredential seed) (SJust (Coin 2_000_000)))

-- | A transaction that drives two items of each purpose, with no redeemers.
driven :: ConwayTx
driven =
    plainTx
        & withInputs (Map.keys spent)
        & withMints [firstSeed Mints, secondSeed Mints]
        & withWithdrawals
            [ (accountOf (scriptCredential (firstSeed Rewards)), 1)
            , (accountOf (scriptCredential (secondSeed Rewards)), 2)
            ]
        & withCertificates
            [ delegation (firstSeed Certifies)
            , deregistration (secondSeed Certifies)
            ]
        & withVotes
            [ DRepVoter (scriptCredential (firstSeed Votes))
            , DRepVoter (scriptCredential (secondSeed Votes))
            ]
        & withProposals
            [ guardedProposal True (firstSeed Proposes)
            , guardedProposal False (secondSeed Proposes)
            ]

{- | The items of a transaction, read back from its decoded body in the
order the ledger gives each purpose its indices.
-}
itemsOf :: ConwayTx -> [Item]
itemsOf tx =
    concat [spends, mints, certs, rewards, votes, proposals]
  where
    body = tx ^. bodyTxL
    spends =
        [ Item
            Spends
            (Spend i)
            (fromMaybe (error "an input nobody produced") (Map.lookup ref spent))
            ("spend " <> refOf ref)
            ("spend " <> refOf ref)
        | (i, ref) <- zip [0 ..] (Set.toAscList (body ^. inputsTxBodyL))
        ]
    MultiAsset minted = body ^. mintTxBodyL
    mints =
        [ Item
            Mints
            (Mint i)
            bytes
            ("mint " <> hexOf bytes)
            ("mint " <> hexOf bytes)
        | (i, PolicyID (ScriptHash h)) <- zip [0 ..] (Map.keys minted)
        , let bytes = hashToBytes h
        ]
    Withdrawals withdrawn = body ^. withdrawalsTxBodyL
    rewards =
        [ Item
            Rewards
            (Reward i)
            bytes
            ("reward " <> accountText account)
            ("reward " <> accountText account)
        | ( i
            , account@(AccountAddress _ (AccountId (ScriptHashObj (ScriptHash h))))
            ) <-
            zip [0 ..] (Map.keys withdrawn)
        , let bytes = hashToBytes h
        ]
    accountText = T.unpack . accountBech32
    certs =
        [ Item
            Certifies
            (Certify (fromIntegral i))
            bytes
            ("certifying " <> show i)
            ("certifying " <> show i <> " " <> kind)
        | (i, cert) <- zip [0 :: Int ..] (toList (body ^. certsTxBodyL))
        , Just (kind, bytes) <- [certScript cert]
        ]
    certScript = \case
        ConwayTxCertDeleg (ConwayDelegCert (ScriptHashObj (ScriptHash h)) _) ->
            Just ("delegation", hashToBytes h)
        ConwayTxCertDeleg (ConwayUnRegCert (ScriptHashObj (ScriptHash h)) _) ->
            Just ("deregistration", hashToBytes h)
        _ -> Nothing
    VotingProcedures votings = body ^. votingProceduresTxBodyL
    votes =
        [ Item
            Votes
            (Vote (fromIntegral i))
            bytes
            ("voting " <> show i)
            ("voting " <> show i <> " " <> voterText voter <> " (unnamed)")
        | (i, voter@(DRepVoter (ScriptHashObj (ScriptHash h)))) <-
            zip [0 :: Int ..] (Map.keys votings)
        , let bytes = hashToBytes h
        ]
    proposals =
        [ Item
            Proposes
            (Propose i)
            (hashToBytes h)
            ("proposing " <> show i)
            ("proposing " <> show i)
        | (i, proposal) <-
            zip [0 ..] (toList (body ^. proposalProceduresTxBodyL))
        , Just (ScriptHash h) <- [guardrail (pProcGovAction proposal)]
        ]
    guardrail = \case
        ParameterChange _ _ (SJust sh) -> Just sh
        TreasuryWithdrawals _ (SJust sh) -> Just sh
        _ -> Nothing

-- | The items of 'driven'.
drivenItems :: [Item]
drivenItems = itemsOf driven

{- | The scripts a package registers the blueprint of the redeemers at: the
first item of each purpose, the one that carries a label too.
-}
registeredScripts :: [ByteString]
registeredScripts = [scriptBytes (firstSeed role) | role <- [minBound ..]]

registered :: Item -> Bool
registered item = itemScript item `elem` registeredScripts

-- | The entities of the overlay: a label for the first item of three purposes, a decoy of another kind for the second.
declaredNames :: [Declared]
declaredNames =
    [ Declared
        "Alpha Spend"
        PaymentScript
        (scriptBytes (firstSeed Spends))
        Nothing
    , Declared
        "Decoy Spend"
        PaymentKey
        (scriptBytes (secondSeed Spends))
        Nothing
    , Declared "Alpha Policy" Policy (scriptBytes (firstSeed Mints)) Nothing
    , Declared
        "Decoy Policy"
        PaymentScript
        (scriptBytes (secondSeed Mints))
        Nothing
    , Declared
        "Alpha Stake"
        StakeScript
        (scriptBytes (firstSeed Rewards))
        Nothing
    , Declared
        "Decoy Stake"
        StakeKey
        (scriptBytes (secondSeed Rewards))
        Nothing
    ]

-- | The label the overlay gives what an item drives.
labelOf :: Item -> Maybe String
labelOf item = lookup (itemRole item, itemScript item) table
  where
    table =
        [ ((Spends, scriptBytes (firstSeed Spends)), "Alpha Spend")
        , ((Mints, scriptBytes (firstSeed Mints)), "Alpha Policy")
        , ((Rewards, scriptBytes (firstSeed Rewards)), "Alpha Stake")
        ]

{- | The name a role gives the titles of the blueprint of its redeemers: a
redeemer is decoded by the blueprint of the script of its own purpose
only when the names it shows are the ones of that role.
-}
roleName :: Role -> String
roleName = \case
    Spends -> "spend"
    Mints -> "mint"
    Rewards -> "reward"
    Certifies -> "certify"
    Votes -> "vote"
    Proposes -> "propose"

{- | The blueprints written for the roles, one each, registered at the
scripts of the first items, and the titles each declares, read back
from its file.
-}
data RoleBlueprints = RoleBlueprints
    { roleFiles :: [(String, FilePath)]
    , roleTitles :: Role -> [String]
    }

writeRoleBlueprints :: FilePath -> IO RoleBlueprints
writeRoleBlueprints dir = do
    written <- forM [minBound .. maxBound] $ \role -> do
        file <- roleBlueprint dir (roleName role)
        titles <- fieldTitles file "Action"
        pure (role, file, titles)
    pure
        RoleBlueprints
            { roleFiles =
                [ (hexOf (scriptBytes (firstSeed role)), file)
                | (role, file, _) <- written
                ]
            , roleTitles = \role ->
                fromMaybe
                    (error "a role without a blueprint")
                    (lookup role [(r, titles) | (r, _, titles) <- written])
            }

-- | The package under test: what it declares and what it types.
data Package = Package
    { named :: Bool
    -- ^ the overlay names the first items
    , typed :: Bool
    -- ^ the blueprint is registered at the second items
    }

{- | The package written and loaded, in a directory, with the titles its
blueprints give the redeemers of each role.
-}
packageOf
    :: FilePath -> Package -> IO (RuleSetPackage, Role -> [String])
packageOf dir p = do
    roles <- writeRoleBlueprints dir
    package <-
        packageWith
            dir
            (if named p then declaredNames else [])
            (if typed p then roleFiles roles else [])
    pure (package, roleTitles roles)

-- | What the view is read under.
data Reading = Reading
    { readPackage :: Maybe Package
    -- ^ no rule set at all
    , readResolved :: Bool
    -- ^ the bundle carries the producers of the inputs
    , readMismatch :: Bool
    -- ^ the data of the registered redeemers is not what the blueprint decodes
    }

-- | The transaction with a redeemer for each item, of the data the reading says.
withEveryRedeemer :: Reading -> ConwayTx
withEveryRedeemer reading =
    driven
        & withRedeemers
            [ (itemPurpose item, dataOf n item, units (fromIntegral n))
            | (n, item) <- numbered
            ]
  where
    dataOf n item
        | readMismatch reading && registered item = mismatching n
        | otherwise = matching n

-- | The items, each with the number its redeemer carries.
numbered :: [(Integer, Item)]
numbered = zip [1 ..] drivenItems

{- | The view of the one transaction of a bundle: with the producers of
the inputs when the reading says so.
-}
viewUnder :: Reading -> IO ([String], Role -> [String])
viewUnder reading = withTempDir "redeemers" $ \dir -> do
    loadedPackage <- traverse (packageOf dir) (readPackage reading)
    let package = fst <$> loadedPackage
        titles = maybe (const []) snd loadedPackage
        tx = withEveryRedeemer reading
        bundle
            | readResolved reading = v2Bundle [tx] [producer]
            | otherwise = v1Bundle [tx]
    pure (firstBlock (bundleView package bundle), titles)
  where
    firstBlock ls = case blocksOf ls of
        b : _ -> b
        [] -> error "no transaction in the view"

-- | The redeemer lines of a view, each with the lines that follow it that are not a row.
redeemerGroups :: [String] -> [[String]]
redeemerGroups block = groups (drop 1 (sectionOf "redeemers" block))
  where
    groups = \case
        [] -> []
        row : rest ->
            let (extra, more) = span (== mismatchLine) rest
            in  (row : extra) : groups more

{- | The lines the view is expected to write for an item, derived from the
reading: the target (named, labelled, unresolved), the data (raw or by the
names of the blueprint) and the mismatch line.
-}
expectedGroup
    :: (Role -> [String]) -> Reading -> (Integer, Item) -> [String]
expectedGroup titles reading (n, item) =
    ("    " <> target <> ": " <> shown <> " " <> unitsText)
        : [mismatchLine | mismatched]
  where
    (mem, steps) = units (fromIntegral n)
    unitsText = "(mem " <> show mem <> ", steps " <> show steps <> ")"
    resolvedItem = readResolved reading || itemRole item /= Spends
    -- a reward account is followed by its name, under a rule set or not
    target
        | itemRole item == Rewards =
            itemNamed item <> " (" <> rewardName <> ")"
        | otherwise = driving
    rewardName = case readPackage reading of
        Just package | named package -> fromMaybe "unnamed" (labelOf item)
        _ -> "unnamed"
    driving = case readPackage reading of
        Nothing -> itemToday item
        Just package
            | itemRole item == Spends && not (readResolved reading) ->
                itemNamed item <> " unresolved"
            | named package ->
                maybe
                    (itemNamed item)
                    (\l -> itemNamed item <> " (" <> l <> ")")
                    (labelOf item)
            | otherwise -> itemNamed item
    decoded = case readPackage reading of
        Just package -> typed package && registered item && resolvedItem
        Nothing -> False
    mismatched = decoded && readMismatch reading
    shown
        | decoded && not (readMismatch reading) =
            typedAction (titles (itemRole item)) n
        | readMismatch reading && registered item =
            renderData (mismatching n)
        | otherwise = renderData (matching n)

{- | The expected groups of a reading and the groups the view wrote, in the
order of the ledger's redeemers: purpose, then index.
-}
agree :: Reading -> Expectation
agree reading = do
    (block, titles) <- viewUnder reading
    redeemerGroups block
        `shouldBe` map (expectedGroup titles reading) numbered

-- * The specs

-- | The order of the items the specs assume is the one of the decoded body.
orderAssumed :: Spec
orderAssumed = describe "the transaction the specs build" $
    it "drives two items of each purpose, each with a script of its own" $ do
        length drivenItems `shouldBe` 12
        forM_ [minBound .. maxBound] $ \role ->
            sort [itemScript i | i <- drivenItems, itemRole i == role]
                `shouldBe` sort
                    [scriptBytes (firstSeed role), scriptBytes (secondSeed role)]
        -- the first item of a purpose is the one at index 0 in the ledger's order
        forM_ [minBound .. maxBound] $ \role ->
            [ itemScript i
            | i <- drivenItems
            , itemRole i == role
            , isFirst (itemPurpose i)
            ]
                `shouldBe` [scriptBytes (firstSeed role)]
  where
    isFirst = \case
        Spend i -> i == 0
        Mint i -> i == 0
        Certify i -> i == 0
        Reward i -> i == 0
        Vote i -> i == 0
        Propose i -> i == 0

-- * view-unchanged-otherwise

withoutRules :: Spec
withoutRules =
    describe
        "with no rule set the view is the golden of the v0.6.6.0 output"
        $ do
            let reading =
                    Reading
                        { readPackage = Nothing
                        , readResolved = True
                        , readMismatch = False
                        }
            it
                "is, byte for byte and in the order written, the golden: the output at 0fe51d0 plus the deposit and refund rows of v0.6.6.0"
                $ do
                    (block, _) <- viewUnder reading
                    expected <- readFile (goldenOf "redeemers-no-rules.golden.txt")
                    unlines block `shouldBe` expected
            it
                "names the input, the policy and the reward account and gives the index of the rest"
                $ agree reading

{- | A view recorded before the redeemer lines changed, with the deposit
and refund rows that v0.6.6.0 adds.
-}
goldenOf :: FilePath -> FilePath
goldenOf name = "test" </> "fixtures" </> "signer-view" </> name

-- * redeemer-target-named

targetsNamed :: Spec
targetsNamed = describe "a redeemer line names what it drives" $ do
    it
        "says the certificate's kind and the voter, and the input, policy and account as before"
        $ agree
            Reading
                { readPackage = Just Package{named = False, typed = False}
                , readResolved = True
                , readMismatch = False
                }
    it "agrees with the certificate rows on the kind of each certificate" $ do
        (block, _) <-
            viewUnder
                Reading
                    { readPackage = Just Package{named = False, typed = False}
                    , readResolved = True
                    , readMismatch = False
                    }
        let certificates = sectionOf "certificates" block
            rows = concat (redeemerGroups block)
        forM_
            [(i, item) | item <- drivenItems, Certify i <- [itemPurpose item]]
            $ \(i, item) -> do
                rows
                    `shouldSatisfy` any
                        (isPrefixOf ("    " <> itemNamed item <> ": "))
                certificates
                    `shouldSatisfy` any
                        ( isPrefixOf
                            ( "    "
                                <> show i
                                <> ": "
                                <> drop
                                    (length ("certifying " <> show i <> " "))
                                    (itemNamed item)
                            )
                        )

labelsOfTargets :: Spec
labelsOfTargets = describe
    "a redeemer line carries the label the view gives the same item elsewhere"
    $ do
        let reading =
                Reading
                    { readPackage = Just Package{named = True, typed = False}
                    , readResolved = True
                    , readMismatch = False
                    }
        it
            "labels the input, the policy and the reward account an entity of the right kind declares, and no other"
            $ agree reading
        it
            "writes the same label on the row of the input, of the withdrawal and on the redeemer"
            $ do
                (block, _) <- viewUnder reading
                let rows = concat (redeemerGroups block)
                forM_ ["Alpha Spend", "Alpha Policy", "Alpha Stake"] $ \label ->
                    filter (isInfixOf ("(" <> label <> ")")) rows
                        `shouldSatisfy` ((== 1) . length)
                sectionOf "inputs" block
                    `shouldSatisfy` any (isInfixOf "(Alpha Spend)")
                sectionOf "withdrawals" block
                    `shouldSatisfy` any (isInfixOf "(Alpha Stake)")
                concat block `shouldSatisfy` (not . isInfixOf "Decoy")

unresolvedSpends :: Spec
unresolvedSpends = describe
    "an input the bundle does not resolve says so on its redeemer line"
    $ do
        it
            "says unresolved of each spent input, and shows its data raw, because no script is known"
            $ agree
                Reading
                    { readPackage = Just Package{named = True, typed = True}
                    , readResolved = False
                    , readMismatch = False
                    }

-- | The kinds of certificate and what the view calls each.
certificateKinds :: Spec
certificateKinds = describe "a certifying redeemer says the kind of its certificate" $
    it "names every kind as the certificates section does" $ do
        let certs =
                [
                    ( ConwayTxCertDeleg
                        (ConwayRegCert (keyCredential 1) (SJust (Coin 2_000_000)))
                    , "registration"
                    )
                , (deregistration 2, "deregistration")
                , (delegation 3, "delegation")
                ,
                    ( ConwayTxCertDeleg
                        ( ConwayRegDelegCert
                            (keyCredential 4)
                            (DelegStake (poolOf 9))
                            (Coin 2_000_000)
                        )
                    , "registration and delegation"
                    )
                ,
                    ( ConwayTxCertGov
                        (ConwayRegDRep (keyCredential 5) (Coin 500_000_000) SNothing)
                    , "DRep registration"
                    )
                ,
                    ( ConwayTxCertGov (ConwayUnRegDRep (keyCredential 6) (Coin 500_000_000))
                    , "DRep deregistration"
                    )
                ,
                    ( ConwayTxCertGov (ConwayUpdateDRep (keyCredential 7) SNothing)
                    , "DRep update"
                    )
                ,
                    ( ConwayTxCertGov
                        (ConwayAuthCommitteeHotKey (keyCredential 8) (keyCredential 9))
                    , "committee hot key authorization"
                    )
                ,
                    ( ConwayTxCertGov
                        (ConwayResignCommitteeColdKey (keyCredential 10) SNothing)
                    , "committee cold key resignation"
                    )
                ,
                    ( RegPoolTxCert (poolRegistrationParams (poolOf 11))
                    , "pool registration"
                    )
                , (RetirePoolTxCert (poolOf 12) (EpochNo 580), "pool retirement")
                ]
            tx =
                plainTx
                    & withCertificates (map fst certs)
                    & withRedeemers
                        [ ( Certify (fromIntegral i)
                          , PLC.I (toInteger i)
                          , units (fromIntegral i)
                          )
                        | i <- [0 .. length certs - 1]
                        ]
        withTempDir "kinds" $ \dir -> do
            package <- packageWith dir [] []
            let block = firstOf (bundleView (Just package) (v1Bundle [tx]))
                rows = drop 1 (sectionOf "redeemers" block)
                certificates = sectionOf "certificates" block
            forM_ (zip [0 :: Int ..] certs) $ \(i, (_, kind)) -> do
                rows
                    `shouldContain` [ "    certifying "
                                        <> show i
                                        <> " "
                                        <> kind
                                        <> ": "
                                        <> show i
                                        <> " (mem "
                                        <> show (fst (units (fromIntegral i)))
                                        <> ", steps "
                                        <> show (snd (units (fromIntegral i)))
                                        <> ")"
                                    ]
                certificates
                    `shouldSatisfy` any (isPrefixOf ("    " <> show i <> ": " <> kind))

-- | The kinds of voter and what the view calls each.
voterKinds :: Spec
voterKinds = describe "a voting redeemer says its voter"
    $ it
        "names a committee member, a DRep and a stake pool, key or script, at the index of the ledger's order"
    $ do
        let voters =
                [ CommitteeVoter (keyCredential 0x21)
                , CommitteeVoter (scriptCredential 0x22)
                , DRepVoter (keyCredential 0x23)
                , DRepVoter (scriptCredential 0x24)
                , StakePoolVoter (poolOf 0x25)
                ]
            tx = plainTx & withVotes voters
            VotingProcedures votings = tx ^. bodyTxL . votingProceduresTxBodyL
            ordered = Map.keys votings
            withData =
                tx
                    & withRedeemers
                        [ (Vote (fromIntegral i), PLC.I (toInteger i), units (fromIntegral i))
                        | i <- [0 .. length ordered - 1]
                        ]
        length ordered `shouldBe` 5
        withTempDir "voters" $ \dir -> do
            package <- packageWith dir [] []
            let rows =
                    drop
                        1
                        ( sectionOf
                            "redeemers"
                            (firstOf (bundleView (Just package) (v1Bundle [withData])))
                        )
            forM_ (zip [0 :: Int ..] ordered) $ \(i, voter) ->
                rows
                    `shouldSatisfy` any
                        ( isPrefixOf
                            ( "    voting "
                                <> show i
                                <> " "
                                <> voterText voter
                                <> " (unnamed): "
                            )
                        )

fallbackToTheIndex :: Spec
fallbackToTheIndex = describe "a redeemer whose index the body holds nothing at" $
    it "says the index, as before, with a rule set too" $
        withTempDir "fallback" $ \dir -> do
            package <- packageWith dir [] []
            let tx =
                    plainTx
                        & withRedeemers
                            [ (Spend 5, PLC.I 1, (1, 2))
                            , (Mint 4, PLC.I 2, (1, 2))
                            , (Reward 2, PLC.I 3, (1, 2))
                            , (Certify 3, PLC.I 4, (1, 2))
                            , (Vote 2, PLC.I 5, (1, 2))
                            , (Propose 1, PLC.I 6, (1, 2))
                            ]
                rows =
                    drop
                        1
                        ( sectionOf
                            "redeemers"
                            (firstOf (bundleView (Just package) (v1Bundle [tx])))
                        )
            forM_
                [ "    spend index 5: 1 "
                , "    mint index 4: 2 "
                , "    reward index 2: 3 "
                , "    certifying 3: 4 "
                , "    voting 2: 5 "
                , "    proposing 1: 6 "
                ]
                $ \prefix -> rows `shouldSatisfy` any (isPrefixOf prefix)

-- * redeemer-typed

typedFields :: Spec
typedFields = describe
    "a redeemer the blueprint of its script decodes is shown by the names of its fields"
    $ do
        it
            "types the redeemer of each purpose by the script the ledger runs for it, and no other"
            $ agree
                Reading
                    { readPackage = Just Package{named = False, typed = True}
                    , readResolved = True
                    , readMismatch = False
                    }
        it "types them and labels them in the same lines" $
            agree
                Reading
                    { readPackage = Just Package{named = True, typed = True}
                    , readResolved = True
                    , readMismatch = False
                    }
        it "shows them raw when the package has no blueprint" $
            agree
                Reading
                    { readPackage = Just Package{named = True, typed = False}
                    , readResolved = True
                    , readMismatch = False
                    }

mismatchedFields :: Spec
mismatchedFields = describe
    "a redeemer the blueprint does not decode is shown raw, with one line saying so"
    $ it "adds the line after each registered redeemer, and after no other"
    $ do
        let reading =
                Reading
                    { readPackage = Just Package{named = True, typed = True}
                    , readResolved = True
                    , readMismatch = True
                    }
        agree reading
        (block, _) <- viewUnder reading
        length (filter (== mismatchLine) block) `shouldBe` 6

-- * terminal safety

terminalSafe :: Spec
terminalSafe = describe
    "the names of a redeemer line reach the terminal through the same filter"
    $ it
        "replaces control and format characters, the tab too, in a label and in a field name"
    $ withTempDir "hostile"
    $ \dir -> do
        titles <- fieldTitles hostileRedeemerBlueprint "Hostile"
        let hostile = "Evil\t\ESC[31m\a\x202E label"
            entities =
                [ Declared
                    (T.pack hostile)
                    PaymentScript
                    (scriptBytes (firstSeed Spends))
                    Nothing
                ]
            tx =
                driven
                    & withRedeemers
                        [ (Spend 0, PLC.I 7, (1, 2))
                        , (Spend 1, PLC.Constr 0 [PLC.I 42], (3, 4))
                        ]
        package <-
            packageWith
                dir
                entities
                [(hexOf (scriptBytes (secondSeed Spends)), hostileRedeemerBlueprint)]
        let block =
                firstOf (bundleView (Just package) (v2Bundle [tx] [producer]))
            rows = drop 1 (sectionOf "redeemers" block)
            ref i = refOf (Set.toAscList (tx ^. bodyTxL . inputsTxBodyL) !! i)
            safe = T.unpack . strictlyVisible . T.pack
            -- the square brackets of a label are shown as parentheses
            safeLabel = map unbracket . safe
            unbracket = \case
                '[' -> '('
                ']' -> ')'
                c -> c
        title <- case titles of
            [one] -> pure one
            _ -> fail "the hostile blueprint has one field"
        rows
            `shouldContain` [ "    spend "
                                <> ref 0
                                <> " ("
                                <> safeLabel hostile
                                <> "): 7 (mem 1, steps 2)"
                            ]
        rows
            `shouldContain` [ "    spend "
                                <> ref 1
                                <> ": Constr 0 {"
                                <> safe title
                                <> ": 42} (mem 3, steps 4)"
                            ]
        forM_ rows $ \row -> row `shouldSatisfy` notElem '\t'

-- * view-unchanged-otherwise, for a transaction with no redeemers

noRedeemers :: Spec
noRedeemers = describe "a transaction with no redeemers"
    $ it
        "has, under a rule set that names and types, the view of the golden: the output at 0fe51d0 plus the deposit and refund rows of v0.6.6.0"
    $ withTempDir "none"
    $ \dir -> do
        (package, _) <- packageOf dir Package{named = True, typed = True}
        let under =
                firstOf (bundleView (Just package) (v2Bundle [driven] [producer]))
        expected <-
            readFile (goldenOf "redeemers-none-under-rules.golden.txt")
        sectionOf "redeemers" under `shouldBe` ["  redeemers: none"]
        unlines under `shouldBe` expected

-- * keri-advance

{- | How the typed spelling of the spend redeemer of the validator reads: the
constructor index, then the fields by the names of the blueprint, a bond
that is a constructor as an object of its fields.
-}
keriTyped :: PLC.Data -> Maybe String
keriTyped = \case
    PLC.Constr 0 [PLC.I payee, bond, PLC.I successor] -> do
        bondText <- bondOf bond
        pure
            ( "Constr 0 {bond: "
                <> bondText
                <> ", payee_output_index: "
                <> show payee
                <> ", successor_index: "
                <> show successor
                <> "}"
            )
    PLC.Constr 1 [PLC.B pkh, PLC.I index] ->
        Just
            ( "Constr 1 {convictor_output_index: "
                <> show index
                <> ", convictor_pkh: 0x"
                <> hexOf pkh
                <> "}"
            )
    _ -> Nothing
  where
    bondOf = \case
        PLC.Constr 0 [] -> Just "{}"
        PLC.Constr 1 [PLC.List []] -> Just "{signatures: []}"
        _ -> Nothing

keriAdvance :: Spec
keriAdvance = describe
    "a checkpoint advance of cardano-keri under its rule set package"
    $ do
        let examples =
                [ ("keep-pays-the-payee", "the payee index and the bond by name")
                ,
                    ( "deposit-needs-no-payee"
                    , "a deposited bond by the names of its fields"
                    )
                ,
                    ( "convict-is-not-an-advance"
                    , "a conviction by the names of its fields"
                    )
                ]
            spendRow tx datum =
                let (i, _, (mem, steps)) = advanceRedeemer tx
                    ref = refOf (Set.toAscList (tx ^. bodyTxL . inputsTxBodyL) !! i)
                in  "    spend "
                        <> ref
                        <> ": "
                        <> datum
                        <> " (mem "
                        <> show mem
                        <> ", steps "
                        <> show steps
                        <> ")"
            dataOfTx tx = let (_, d, _) = advanceRedeemer tx in d
        forM_ examples $ \(file, what) ->
            it ("shows " <> what <> " (" <> file <> ")") $ do
                tx <- recorded ("examples" </> file <> ".hex")
                block <- advanceBlock tx
                let expected =
                        fromMaybe
                            (error "data the oracle does not know")
                            (keriTyped (dataOfTx tx))
                drop 1 (sectionOf "redeemers" block)
                    `shouldBe` [spendRow tx expected]
        it "names the payee index and the bond of the honest advance" $ do
            tx <- recorded "examples/keep-pays-the-payee.hex"
            dataOfTx tx
                `shouldBe` PLC.Constr 0 [PLC.I 1, PLC.Constr 0 [], PLC.I 0]
            block <- advanceBlock tx
            concat (sectionOf "redeemers" block)
                `shouldSatisfy` isInfixOf "payee_output_index: 1"
            concat (sectionOf "redeemers" block)
                `shouldSatisfy` isInfixOf "bond: {}"
        it
            "says the redeemer does not match when its fields are not the blueprint's"
            $ do
                tx <- recorded "examples/keep-pays-the-payee.hex"
                let altered = mismatchedAdvance tx
                block <- advanceBlock altered
                drop 1 (sectionOf "redeemers" block)
                    `shouldBe` [ spendRow altered (renderData (dataOfTx altered))
                               , mismatchLine
                               ]

-- | The first block of a view: the lines of the one transaction.
firstOf :: [String] -> [String]
firstOf ls = case blocksOf ls of
    b : _ -> b
    [] -> error "no transaction in the view"
