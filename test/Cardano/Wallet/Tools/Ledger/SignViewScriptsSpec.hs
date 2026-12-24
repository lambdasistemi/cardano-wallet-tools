{-# LANGUAGE DataKinds #-}
{-# LANGUAGE PatternSynonyms #-}

{- |
Module      : Cardano.Wallet.Tools.Ledger.SignViewScriptsSpec
Description : What the signer's view says of scripts, certificates and withdrawals
License     : Apache-2.0

The view is a function of the bundle and the rule set, so these specs call
it and read its lines. Every script is built with the ledger and every
hash, size and reward address in an expected line is obtained from a
producer (the ledger's script hash, the bytes the ledger holds for the
script, the bech32 encoder over the ledger's serialisation of the
account), never copied from the output under test. Each guard has its
control: the credential of the other kind, the output with nothing to
show, the transaction that differs only by one witness-set script.
-}
module Cardano.Wallet.Tools.Ledger.SignViewScriptsSpec (spec) where

import Cardano.Ledger.Address (Withdrawals (..))
import Cardano.Ledger.Api.Tx (bodyTxL)
import Cardano.Ledger.Api.Tx.Body (withdrawalsTxBodyL)
import Cardano.Ledger.Api.Tx.Cert
    ( pattern RegPoolTxCert
    , pattern RetirePoolTxCert
    )
import Cardano.Ledger.BaseTypes (EpochNo (..), StrictMaybe (..))
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Conway.TxCert
    ( ConwayDelegCert (..)
    , ConwayGovCert (..)
    , ConwayTxCert (..)
    , Delegatee (..)
    )
import Cardano.Ledger.Core (Script, TxCert)
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.DRep (DRep (..))
import Control.Monad (forM_)
import Data.Aeson (eitherDecodeStrict)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.Function ((&))
import Data.List (isInfixOf, isPrefixOf, sortOn)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Lens.Micro ((^.))
import Support.BeforeSigning (asBefore)
import Support.Ledger
import Support.SignView
import Support.SignViewFlow (adaFigure)
import Support.SignViewScripts
import Support.Vault (withTempDir)
import Support.Wallet (Run (..))
import System.Exit (ExitCode (..))
import Test.Hspec

spec :: Spec
spec = describe "the signer's view of scripts, certificates and withdrawals" $ do
    referenceScriptShown
    witnessScriptsShown
    certificatesShown
    withdrawalsShown
    foreignScriptVisible
    sectionOrder
    namedFromTheOverlay
    terminalSafe
    recordedBundle

-- | The first block of a view: the lines of the one transaction.
blockOf' :: [String] -> [String]
blockOf' ls = case blocksOf ls of
    b : _ -> b
    [] -> error "no transaction in the view"

hex :: ByteString -> String
hex = BC.unpack . B16.encode

-- | The lines indented under a line of a block that starts with the prefix.
underneath :: String -> [String] -> [String]
underneath prefix block =
    case dropWhile (not . isPrefixOf prefix) block of
        [] -> []
        _ : rest -> takeWhile (isPrefixOf "    ") rest

-- | The view of a transaction with no rules.
viewBlock :: ConwayTx -> [String]
viewBlock = blockOf' . plainView

-- * reference-script-shown

referenceScriptShown :: Spec
referenceScriptShown = describe
    "an output that carries a reference script shows its hash, language and size"
    $ do
        let scripts =
                [ scriptOf PlutusV2 0x21 120
                , scriptOf PlutusV3 0x22 200
                , scriptOf PlutusV1 0x23 150
                , scriptOf Native 0x24 0
                ]
            languages = [PlutusV2, PlutusV3, PlutusV1, Native]
            outputs =
                [ outputWithScript (addressOf fixedKey) 2_000_000 s
                | s <- scripts
                ]
                    <> [keyOutputOf fixedKey 3_000_000]
            tx = plainTx & withOutputs outputs
            block = viewBlock tx
            rowOf language script =
                "    reference script: "
                    <> hex (scriptHashBytes script)
                    <> " "
                    <> languageText language
                    <> ", "
                    <> show (scriptSizeOf script)
                    <> " bytes"
        it "puts one row under each output that carries a script" $
            forM_ (zip3 [0 :: Int ..] languages scripts) $
                \(k, language, script) ->
                    underneath ("  output " <> show k <> ":") block
                        `shouldBe` [rowOf language script]
        it "puts nothing under an output that carries none" $
            underneath "  output 4:" block `shouldBe` []
        it
            "counts the size in the bytes the ledger holds, which grow with the program"
            $ do
                let small = scriptOf PlutusV2 0x40 100
                    large = scriptOf PlutusV2 0x40 180
                scriptSizeOf small `shouldBe` 100
                scriptSizeOf large `shouldBe` 180
                let sized s =
                        viewBlock
                            ( plainTx
                                & withOutputs
                                    [outputWithScript (addressOf fixedKey) 2_000_000 s]
                            )
                underneath "  output 0:" (sized small)
                    `shouldBe` [rowOf PlutusV2 small]
                underneath "  output 0:" (sized large)
                    `shouldBe` [rowOf PlutusV2 large]
        it "shows the script of the collateral return" $ do
            let script = scriptOf PlutusV3 0x25 130
                returned =
                    plainTx
                        & withCollateralReturn
                            (outputWithScript (addressOf fixedKey) 3_000_000 script)
                rows = underneath "  collateral return:" (viewBlock returned)
            rows `shouldBe` [rowOf PlutusV3 script]
        it "shows no reference script of a transaction with none" $
            concat (viewBlock plainTx)
                `shouldSatisfy` (not . isInfixOf "reference script")

-- * witness-scripts-shown

witnessScriptsShown :: Spec
witnessScriptsShown = describe
    "the witness set's scripts are listed by hash and language"
    $ do
        let scripts =
                [ (PlutusV2, scriptOf PlutusV2 0x31 100)
                , (PlutusV1, scriptOf PlutusV1 0x32 110)
                , (Native, scriptOf Native 0x33 0)
                , (PlutusV3, scriptOf PlutusV3 0x34 90)
                ]
            tx = plainTx & withWitnessScripts (map snd scripts)
            block = viewBlock tx
        it "lists each script once, by hash, with its language" $ do
            let wanted =
                    [ "    " <> hex (scriptHashBytes s) <> " " <> languageText l
                    | (l, s) <- sortOn (scriptHashBytes . snd) scripts
                    ]
            sectionOf "witness scripts" block
                `shouldBe` ("  witness scripts: 4" : wanted)
        it "states its absence when the witness set has no script" $ do
            let ls = filter (isPrefixOf "  witness scripts:") (viewBlock plainTx)
            ls `shouldBe` ["  witness scripts: none"]
        it "does not state an absence beside scripts" $
            block `shouldSatisfy` notElem "  witness scripts: none"

-- * certificates-shown

-- | A certificate, and the text its row carries after the index.
certificateRows :: [(TxCert ConwayEra, String)]
certificateRows =
    [
        ( ConwayTxCertDeleg
            (ConwayRegCert (keyCredential 0x01) (SJust (Coin 2_000_000)))
        , "registration key " <> cred 0x01 <> ", deposit 2.000000 ADA"
        )
    ,
        ( ConwayTxCertDeleg (ConwayRegCert (keyCredential 0x02) SNothing)
        , "registration key " <> cred 0x02
        )
    ,
        ( ConwayTxCertDeleg
            (ConwayUnRegCert (scriptCredential 0x03) (SJust (Coin 2_000_000)))
        , "deregistration script " <> cred 0x03 <> ", refund 2.000000 ADA"
        )
    ,
        ( ConwayTxCertDeleg
            (ConwayDelegCert (keyCredential 0x04) (DelegStake (poolOf 0x05)))
        , "delegation key " <> cred 0x04 <> ", to pool " <> cred 0x05
        )
    ,
        ( ConwayTxCertDeleg
            ( ConwayDelegCert
                (scriptCredential 0x06)
                (DelegVote (DRepKeyHash (keyHash 0x07)))
            )
        , "delegation script " <> cred 0x06 <> ", to DRep key " <> cred 0x07
        )
    ,
        ( ConwayTxCertDeleg
            ( ConwayDelegCert
                (keyCredential 0x08)
                (DelegVote (DRepScriptHash (scriptHash 0x09)))
            )
        , "delegation key " <> cred 0x08 <> ", to DRep script " <> cred 0x09
        )
    ,
        ( ConwayTxCertDeleg
            (ConwayDelegCert (keyCredential 0x0a) (DelegVote DRepAlwaysAbstain))
        , "delegation key " <> cred 0x0a <> ", to DRep always abstain"
        )
    ,
        ( ConwayTxCertDeleg
            ( ConwayDelegCert
                (keyCredential 0x0b)
                (DelegVote DRepAlwaysNoConfidence)
            )
        , "delegation key " <> cred 0x0b <> ", to DRep always no confidence"
        )
    ,
        ( ConwayTxCertDeleg
            ( ConwayDelegCert
                (keyCredential 0x0c)
                (DelegStakeVote (poolOf 0x0d) (DRepKeyHash (keyHash 0x0e)))
            )
        , "delegation key "
            <> cred 0x0c
            <> ", to pool "
            <> cred 0x0d
            <> ", to DRep key "
            <> cred 0x0e
        )
    ,
        ( ConwayTxCertDeleg
            ( ConwayRegDelegCert
                (keyCredential 0x0f)
                (DelegStake (poolOf 0x10))
                (Coin 2_000_000)
            )
        , "registration and delegation key "
            <> cred 0x0f
            <> ", deposit 2.000000 ADA, to pool "
            <> cred 0x10
        )
    ,
        ( ConwayTxCertGov
            (ConwayRegDRep (keyCredential 0x11) (Coin 500_000_000) SNothing)
        , "DRep registration key "
            <> cred 0x11
            <> ", deposit 500.000000 ADA"
        )
    ,
        ( ConwayTxCertGov
            (ConwayUnRegDRep (scriptCredential 0x12) (Coin 500_000_000))
        , "DRep deregistration script "
            <> cred 0x12
            <> ", refund 500.000000 ADA"
        )
    ,
        ( ConwayTxCertGov (ConwayUpdateDRep (keyCredential 0x13) SNothing)
        , "DRep update key " <> cred 0x13
        )
    ,
        ( ConwayTxCertGov
            ( ConwayAuthCommitteeHotKey
                (keyCredential 0x14)
                (scriptCredential 0x15)
            )
        , "committee hot key authorization cold key "
            <> cred 0x14
            <> ", hot script "
            <> cred 0x15
        )
    ,
        ( ConwayTxCertGov
            (ConwayResignCommitteeColdKey (scriptCredential 0x16) SNothing)
        , "committee cold key resignation script " <> cred 0x16
        )
    ,
        ( RetirePoolTxCert (poolOf 0x17) (EpochNo 580)
        , "pool retirement " <> cred 0x17 <> ", epoch 580"
        )
    ]
  where
    cred seed = hex (BS.replicate 28 seed) <> " (unnamed)"
    keyHash = poolOf
    scriptHash seed = case scriptCredential seed of
        ScriptHashObj h -> h
        KeyHashObj _ -> error "not a script"

certificatesShown :: Spec
certificatesShown = describe
    "certificates are listed in body order by kind, credential, amount and target"
    $ do
        let certs = map fst certificateRows
            tx = plainTx & withCertificates certs
            block = viewBlock tx
            numbered rows =
                [ "    " <> show k <> ": " <> row
                | (k, row) <- zip [0 :: Int ..] rows
                ]
        it "shows one row for each certificate, the index first" $
            sectionOf "certificates" block
                `shouldBe` ( "  certificates: " <> show (length certs)
                                : numbered (map snd certificateRows)
                           )
        it "shows them in the order of the body, whatever the kind" $ do
            let reversed = plainTx & withCertificates (reverse certs)
            sectionOf "certificates" (viewBlock reversed)
                `shouldBe` ( "  certificates: " <> show (length certs)
                                : numbered (reverse (map snd certificateRows))
                           )
        it "states its absence when the body has no certificate" $
            filter (isPrefixOf "  certificates:") (viewBlock plainTx)
                `shouldBe` ["  certificates: none"]
        it "shows the pool of a pool registration" $ do
            let params = poolRegistrationParams (poolOf 0x18)
                row =
                    sectionOf
                        "certificates"
                        (viewBlock (plainTx & withCertificates [RegPoolTxCert params]))
            row
                `shouldSatisfy` any (isInfixOf ("pool registration " <> hex (BS.replicate 28 0x18)))
        it "shows a pool by its hash alone, with no key or script marker" $ do
            let rows =
                    sectionOf
                        "certificates"
                        ( viewBlock
                            ( plainTx
                                & withCertificates
                                    [ RegPoolTxCert (poolRegistrationParams (poolOf 0x18))
                                    , RetirePoolTxCert (poolOf 0x19) (EpochNo 7)
                                    ]
                            )
                        )
            rows
                `shouldBe` [ "  certificates: 2"
                           , "    0: pool registration "
                                <> hex (BS.replicate 28 0x18)
                                <> " (unnamed)"
                           , "    1: pool retirement "
                                <> hex (BS.replicate 28 0x19)
                                <> " (unnamed), epoch 7"
                           ]

-- * withdrawals-shown

withdrawalsShown :: Spec
withdrawalsShown = describe
    "withdrawals are listed with their reward address and amount"
    $ do
        let entries =
                [ (accountOf (keyCredential 0x41), 1_500_000)
                , (accountOf (scriptCredential 0x42), 25_000_000)
                , (accountOf (keyCredential 0x43), 0)
                ]
            tx = plainTx & withWithdrawals entries
            carried =
                Map.toAscList
                    (unWithdrawals (tx ^. bodyTxL . withdrawalsTxBodyL))
        it "shows one row for each, with the address the ledger spells it as" $ do
            length carried `shouldBe` 3
            sectionOf "withdrawals" (viewBlock tx)
                `shouldBe` ( "  withdrawals: 3"
                                : [ "    "
                                    <> T.unpack (accountBech32 account)
                                    <> " (unnamed) "
                                    <> adaFigure lovelace
                                    <> " ADA"
                                  | (account, Coin lovelace) <- carried
                                  ]
                           )
        it "states its absence when the body has no withdrawal" $
            filter (isPrefixOf "  withdrawals:") (viewBlock plainTx)
                `shouldBe` ["  withdrawals: none"]

-- * stranger-script-visible

foreignScriptVisible :: Spec
foreignScriptVisible = describe
    "a transaction that differs only by one witness-set script has another view"
    $ it
        "shows the stranger script, though the body and its identity are the same"
    $ do
        let honest = plainTx & withWitnessScripts [scriptOf PlutusV2 0x51 100]
            stranger =
                plainTx
                    & withWitnessScripts
                        [scriptOf PlutusV2 0x51 100, scriptOf PlutusV3 0x52 100]
            strangerHash = hex (scriptHashBytes (scriptOf PlutusV3 0x52 100))
        identityOf stranger `shouldBe` identityOf honest
        plainView stranger `shouldNotBe` plainView honest
        concat (viewBlock stranger) `shouldSatisfy` isInfixOf strangerHash
        concat (viewBlock honest)
            `shouldSatisfy` (not . isInfixOf strangerHash)

-- * order

sectionOrder :: Spec
sectionOrder = describe
    "the new sections sit between the references and the redeemers"
    $ it
        "lists certificates, withdrawals and witness scripts after the reference inputs"
    $ do
        let block = viewBlock plainTx
            at prefix = length (takeWhile (not . isPrefixOf prefix) block)
        at "  reference inputs:" `shouldSatisfy` (< at "  certificates:")
        at "  certificates:" `shouldSatisfy` (< at "  withdrawals:")
        at "  withdrawals:" `shouldSatisfy` (< at "  witness scripts:")
        at "  witness scripts:" `shouldSatisfy` (< at "  redeemers:")
        at "  redeemers:" `shouldSatisfy` (< length block)

-- * names

-- | The overlay: each credential once under its own kind, and decoys of another kind.
declaredNames :: [Declared]
declaredNames =
    [ Declared
        "Ref Script"
        PaymentScript
        (scriptHashBytes refScript)
        Nothing
    , Declared
        "Witness Policy"
        Policy
        (scriptHashBytes witnessScript)
        Nothing
    , Declared "Staker" StakeKey (BS.replicate 28 0x61) Nothing
    , Declared "Stake Script" StakeScript (BS.replicate 28 0x62) Nothing
    , Declared "Pool Alpha" PoolId (BS.replicate 28 0x63) Nothing
    , Declared "Rep Key" DRepKey (BS.replicate 28 0x64) Nothing
    , Declared "Cold One" CommitteeColdKey (BS.replicate 28 0x65) Nothing
    , Declared
        "Hot Script"
        CommitteeHotScript
        (BS.replicate 28 0x66)
        Nothing
    , Declared "Payer" StakeKey (BS.replicate 28 0x67) Nothing
    , -- the decoys: the bytes of a credential declared as a kind that cannot name it
      Declared
        "Decoy Key For Ref"
        PaymentKey
        (scriptHashBytes refScript)
        Nothing
    , Declared
        "Decoy Key For Witness"
        PaymentKey
        (scriptHashBytes witnessScript)
        Nothing
    , Declared
        "Decoy Payment For Stake"
        PaymentKey
        (BS.replicate 28 0x61)
        Nothing
    , Declared
        "Decoy Script For Stake Key"
        StakeScript
        (BS.replicate 28 0x67)
        Nothing
    , Declared
        "Decoy Key For Stake Script"
        StakeKey
        (BS.replicate 28 0x62)
        Nothing
    ]

refScript, witnessScript :: Script ConwayEra
refScript = scriptOf PlutusV2 0x71 100
witnessScript = scriptOf PlutusV3 0x72 100

namedTx :: ConwayTx
namedTx =
    plainTx
        & withOutputs
            [outputWithScript (addressOf fixedKey) 2_000_000 refScript]
        & withWitnessScripts [witnessScript]
        & withCertificates
            [ ConwayTxCertDeleg
                (ConwayRegCert (keyCredential 0x61) (SJust (Coin 2_000_000)))
            , ConwayTxCertDeleg
                (ConwayUnRegCert (scriptCredential 0x62) (SJust (Coin 2_000_000)))
            , ConwayTxCertDeleg
                ( ConwayDelegCert
                    (keyCredential 0x61)
                    (DelegStakeVote (poolOf 0x63) (DRepKeyHash (poolOf 0x64)))
                )
            , ConwayTxCertGov
                ( ConwayAuthCommitteeHotKey
                    (keyCredential 0x65)
                    (scriptCredential 0x66)
                )
            , RetirePoolTxCert (poolOf 0x63) (EpochNo 9)
            ]
        & withWithdrawals
            [ (accountOf (keyCredential 0x67), 10)
            , (accountOf (scriptCredential 0x62), 20)
            ]

namedFromTheOverlay :: Spec
namedFromTheOverlay = describe
    "scripts, credentials, pools and reward addresses carry the label an overlay entity declares"
    $ do
        let namedView = withTempDir "names" $ \dir -> do
                package <- namingPackage dir declaredNames
                pure (blockOf' (bundleView (Just package) (v1Bundle [namedTx])))
            plain = viewBlock namedTx
        it "labels a reference script and a witness script by their hash" $ do
            named <- namedView
            underneath "  output 0:" named
                `shouldBe` [ "    reference script: "
                                <> hex (scriptHashBytes refScript)
                                <> " (Ref Script) Plutus V2, "
                                <> show (scriptSizeOf refScript)
                                <> " bytes"
                           ]
            sectionOf "witness scripts" named
                `shouldBe` [ "  witness scripts: 1"
                           , "    "
                                <> hex (scriptHashBytes witnessScript)
                                <> " (Witness Policy) Plutus V3"
                           ]
        it
            "shows every name of a script hash declared under two kinds, in the order of the names, once"
            $ withTempDir "twice"
            $ \dir -> do
                package <-
                    namingPackage
                        dir
                        [ Declared
                            "Spender"
                            PaymentScript
                            (scriptHashBytes witnessScript)
                            Nothing
                        , Declared
                            "Minter"
                            Policy
                            (scriptHashBytes witnessScript)
                            Nothing
                        , Declared
                            "Minter"
                            StakeScript
                            (scriptHashBytes witnessScript)
                            Nothing
                        ]
                let named = blockOf' (bundleView (Just package) (v1Bundle [namedTx]))
                sectionOf "witness scripts" named
                    `shouldBe` [ "  witness scripts: 1"
                               , "    "
                                    <> hex (scriptHashBytes witnessScript)
                                    <> " (Minter, Spender) Plutus V3"
                               ]
        it "labels the credential, the pool and the DRep of a certificate" $ do
            named <- namedView
            let rows = sectionOf "certificates" named
            rows
                `shouldContain` [ "    0: registration key "
                                    <> hex (BS.replicate 28 0x61)
                                    <> " (Staker), deposit 2.000000 ADA"
                                , "    1: deregistration script "
                                    <> hex (BS.replicate 28 0x62)
                                    <> " (Stake Script), refund 2.000000 ADA"
                                , "    2: delegation key "
                                    <> hex (BS.replicate 28 0x61)
                                    <> " (Staker), to pool "
                                    <> hex (BS.replicate 28 0x63)
                                    <> " (Pool Alpha), to DRep key "
                                    <> hex (BS.replicate 28 0x64)
                                    <> " (Rep Key)"
                                , "    3: committee hot key authorization cold key "
                                    <> hex (BS.replicate 28 0x65)
                                    <> " (Cold One), hot script "
                                    <> hex (BS.replicate 28 0x66)
                                    <> " (Hot Script)"
                                , "    4: pool retirement "
                                    <> hex (BS.replicate 28 0x63)
                                    <> " (Pool Alpha), epoch 9"
                                ]
        it "labels a withdrawal by the credential of its reward address" $ do
            named <- namedView
            let rows = sectionOf "withdrawals" named
                row seed ada label =
                    "    "
                        <> T.unpack (accountBech32 (accountOf (credentialOf seed)))
                        <> " ("
                        <> label
                        <> ") "
                        <> ada
                        <> " ADA"
                credentialOf seed
                    | seed == 0x62 = scriptCredential seed
                    | otherwise = keyCredential seed
            rows `shouldContain` [row 0x67 "0.000010" "Payer"]
            rows `shouldContain` [row 0x62 "0.000020" "Stake Script"]
        it
            "names by the kind of the credential: the decoys of another kind name nothing"
            $ do
                named <- namedView
                -- the rows that the entities do name are there, so the absence of a decoy means something
                concat named `shouldSatisfy` isInfixOf "(Staker)"
                concat named `shouldSatisfy` isInfixOf "(Ref Script)"
                concat named `shouldSatisfy` (not . isInfixOf "Decoy")
        it "shows no label at all when there is no rule set" $ do
            let cred seed = hex (BS.replicate 28 seed) <> " (unnamed)"
                withdrawal credential ada =
                    "    "
                        <> T.unpack (accountBech32 (accountOf credential))
                        <> " (unnamed) "
                        <> ada
                        <> " ADA"
            sectionOf "certificates" plain
                `shouldBe` [ "  certificates: 5"
                           , "    0: registration key "
                                <> cred 0x61
                                <> ", deposit 2.000000 ADA"
                           , "    1: deregistration script "
                                <> cred 0x62
                                <> ", refund 2.000000 ADA"
                           , "    2: delegation key "
                                <> cred 0x61
                                <> ", to pool "
                                <> cred 0x63
                                <> ", to DRep key "
                                <> cred 0x64
                           , "    3: committee hot key authorization cold key "
                                <> cred 0x65
                                <> ", hot script "
                                <> cred 0x66
                           , "    4: pool retirement " <> cred 0x63 <> ", epoch 9"
                           ]
            sectionOf "withdrawals" plain
                `shouldBe` [ "  withdrawals: 2"
                           , withdrawal (scriptCredential 0x62) "0.000020"
                           , withdrawal (keyCredential 0x67) "0.000010"
                           ]
            drop 1 (sectionOf "witness scripts" plain)
                `shouldSatisfy` (not . any (isInfixOf "("))
            underneath "  output 0:" plain
                `shouldSatisfy` (not . any (isInfixOf "("))

-- * terminal-safe

hostile :: String
hostile = "Evil\x202E\x200B\x07\x1b[2J\tname"

terminalSafe :: Spec
terminalSafe = describe "no new line can move the terminal"
    $ it
        "shows every label with control and format characters replaced, the tab too, and every new line is free of them"
    $ withTempDir "hostile"
    $ \dir -> do
        package <-
            namingPackage
                dir
                [ Declared
                    (T.pack hostile)
                    PaymentScript
                    (scriptHashBytes refScript)
                    Nothing
                , Declared
                    (T.pack hostile)
                    Policy
                    (scriptHashBytes witnessScript)
                    Nothing
                , Declared (T.pack hostile) StakeKey (BS.replicate 28 0x67) Nothing
                , Declared (T.pack hostile) StakeKey (BS.replicate 28 0x61) Nothing
                , Declared (T.pack hostile) StakeScript (BS.replicate 28 0x62) Nothing
                , Declared (T.pack hostile) PoolId (BS.replicate 28 0x63) Nothing
                , Declared (T.pack hostile) DRepKey (BS.replicate 28 0x64) Nothing
                ]
        let ls = bundleView (Just package) (v1Bundle [namedTx])
            -- the square brackets of a label are shown as parentheses
            safe =
                map unbracket (T.unpack (strictlyVisible (T.pack hostile)))
            unbracket = \case
                '[' -> '('
                ']' -> ')'
                c -> c
            block = blockOf' ls
            labelled = "(" <> safe <> ")"
            newLines =
                underneath "  output 0:" block
                    <> sectionOf "witness scripts" block
                    <> sectionOf "certificates" block
                    <> sectionOf "withdrawals" block
        -- the labels are there, so the absence of a control character means something
        length (filter (isInfixOf labelled) newLines) `shouldSatisfy` (>= 8)
        -- no new line carries a control or format character, a tab included
        concatMap (filter unsafeChar) newLines `shouldBe` []
        -- and the view as a whole is as safe as it ever was (its tab-separated rows excepted)
        all (\l -> T.unpack (independentVisible (T.pack l)) == l) ls
            `shouldBe` True

-- * the recorded bundle

recordedBundle :: Spec
recordedBundle = describe
    "the recorded bundle of scripts, certificates and a withdrawal"
    $ do
        it "is what the producer writes" $ do
            recorded <- BS.readFile scriptsBundleFile
            eitherDecodeStrict recorded `shouldBe` Right scriptsBundleValue
        it
            "is shown by the process, with every new section, before the passphrase is asked"
            $ do
                run <- signViewRun Nothing (show magic) scriptsBundleFile
                runExit run `shouldBe` ExitFailure 25
                golden <- readFile scriptsGoldenFile
                asBefore (runErr run) `shouldReturn` golden
                forM_
                    ["reference script", "witness scripts", "certificates", "withdrawals"]
                    $ \what ->
                        lines golden `shouldSatisfy` any (isInfixOf what)
