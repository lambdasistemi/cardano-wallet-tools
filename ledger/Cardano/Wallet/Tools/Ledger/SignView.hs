{-# LANGUAGE PatternSynonyms #-}

{- |
Module      : Cardano.Wallet.Tools.Ledger.SignView
Description : The sections of a transaction a signer reads before signing
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The lines the signer's view writes for a transaction beyond its fee and
payments: who it takes value from and who it gives it to, when it may be
included, its metadata, its inputs, its collateral and its reference
inputs, and the datum of each output. Every line is computed from the
decoded transaction and from what the bundle's resolution holds of the
outputs it references; nothing the bundle's writer says about its
transactions is read.

The metadata is shown as the transaction's only when the hash of the
auxiliary data as carried equals the hash the body commits to. Every text
that comes from the transaction, a rule set or an overlay goes through the
terminal-safe filter of "Cardano.Wallet.Tools.Ledger.Rules".
-}
module Cardano.Wallet.Tools.Ledger.SignView
    ( -- * What a signer reads first
      netFlowLines
    , validityLines

      -- * The sections of one transaction
    , transactionSections

      -- * What an output carries
    , outputDatumLines

      -- * Spelling shared with the payments
    , outputText
    , outputScriptLines

      -- * The inputs the graph cannot hold
    , byronInputLines
    ) where

import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Address
    ( AccountAddress (..)
    , AccountId (..)
    , Addr (..)
    , Withdrawals (..)
    )
import Cardano.Ledger.Api.Scripts.Data
    ( Datum (..)
    , binaryDataToData
    )
import Cardano.Ledger.Api.Tx (Tx, auxDataTxL, bodyTxL, witsTxL)
import Cardano.Ledger.Api.Tx.AuxData
    ( Metadatum (..)
    , metadataTxAuxDataL
    )
import Cardano.Ledger.Api.Tx.Body
    ( ValidityInterval (..)
    , auxDataHashTxBodyL
    , certsTxBodyL
    , collateralInputsTxBodyL
    , collateralReturnTxBodyL
    , inputsTxBodyL
    , mintTxBodyL
    , proposalProceduresTxBodyL
    , referenceInputsTxBodyL
    , reqSignerHashesTxBodyL
    , totalCollateralTxBodyL
    , vldtTxBodyL
    , votingProceduresTxBodyL
    , withdrawalsTxBodyL
    )
import Cardano.Ledger.Api.Tx.Cert
    ( getScriptWitnessTxCert
    , pattern RegPoolTxCert
    , pattern RetirePoolTxCert
    )
import Cardano.Ledger.Api.Tx.Out
    ( TxOut
    , addrTxOutL
    , datumTxOutL
    , referenceScriptTxOutL
    , valueTxOutL
    )
import Cardano.Ledger.Api.Tx.Wits
    ( AsIx (..)
    , Redeemers
    , TxDats (..)
    , datsTxWitsL
    , rdmrsTxWitsL
    , scriptTxWitsL
    , unRedeemers
    )
import Cardano.Ledger.BaseTypes
    ( EpochNo (..)
    , SlotNo (..)
    , StrictMaybe (..)
    , TxIx (..)
    )
import Cardano.Ledger.Binary (Term (..), decodeFull', serialize')
import Cardano.Ledger.Binary qualified as Binary
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Conway.Governance
    ( GovAction (..)
    , ProposalProcedure (..)
    , Voter (..)
    , VotingProcedures (..)
    )
import Cardano.Ledger.Conway.Scripts
    ( AlonzoScript (..)
    , ConwayPlutusPurpose (..)
    , PlutusScript (..)
    )
import Cardano.Ledger.Conway.TxCert
    ( ConwayDelegCert (..)
    , ConwayGovCert (..)
    , ConwayTxCert (..)
    , Delegatee (..)
    )
import Cardano.Ledger.Core
    ( Script
    , TxBody
    , TxCert
    , TxLevel (TopTx)
    , eraProtVerHigh
    , hashScript
    , hashTxAuxData
    , originalBytesSize
    )
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.DRep (DRep (..))
import Cardano.Ledger.Hashes
    ( ScriptHash (..)
    , extractHash
    , unTxAuxDataHash
    )
import Cardano.Ledger.Keys (KeyHash (..))
import Cardano.Ledger.Mary.Value
    ( AssetName (..)
    , MaryValue (..)
    , MultiAsset (..)
    , PolicyID (..)
    , flattenMultiAsset
    )
import Cardano.Ledger.Plutus.Data (Data)
import Cardano.Ledger.Plutus.ExUnits (ExUnits (..))
import Cardano.Ledger.State (StakePoolParams (..))
import Cardano.Ledger.TxIn (TxId (..), TxIn (..))
import Cardano.Tx.Blueprint (OpenValue (..))
import Cardano.Tx.Graph.Emit.Blueprint
    ( BlueprintDecodeResult (..)
    , RdmrPurpose (..)
    , decodeDatumForOutput
    , decodeRedeemerForPurpose
    )
import Cardano.Tx.RuleSet (RuleSetPackage (..))
import Cardano.Wallet.Tools.Ledger.Amount
    ( adaText
    , groupedText
    , signedAdaText
    , signedText
    )
import Cardano.Wallet.Tools.Ledger.Bundle (BundleTransaction (..))
import Cardano.Wallet.Tools.Ledger.Envelope (hexText)
import Cardano.Wallet.Tools.Ledger.Names
    ( Names
    , accountNamed
    , addressNamed
    , credentialNamed
    , ownerNamed
    , policyLabel
    , poolNamed
    , requiredSignerNamed
    , rewardsNamed
    , scriptLabel
    , spentLabel
    )
import Cardano.Wallet.Tools.Ledger.NetFlow
    ( Amounts (..)
    , NetFlow (..)
    , Owner (..)
    , OwnerFlow (..)
    , netAda
    , netFlow
    )
import Cardano.Wallet.Tools.Ledger.NetworkTime (slotTime)
import Cardano.Wallet.Tools.Ledger.Resolution
    ( Resolution
    , resolvedOutputs
    )
import Cardano.Wallet.Tools.Ledger.Rules (visible)
import Data.Bits (shiftL, shiftR, testBit, xor, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Short qualified as SBS
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Word (Word32, Word64, Word8)
import Lens.Micro ((^.))

type ConwayTx = Tx TopTx ConwayEra

-- | The number of assets of a value, spelled as the payments spell it.
assetsText :: MaryValue -> Text
assetsText (MaryValue _ (MultiAsset byPolicy)) =
    T.pack (show k) <> if k == 1 then " asset" else " assets"
  where
    k = sum (map Map.size (Map.elems byPolicy))

-- * What a signer reads first

{- | The block of the net flow by owner: what each owner loses or gains,
what else moves value and what does not add up. It is computed from the
body and from the outputs its spending inputs reference; when the bundle
carries nothing to resolve them with, or one of them is not resolved, one
line says that it cannot be computed.
-}
netFlowLines
    :: Names
    -> Maybe Resolution
    -- ^ nothing for a bundle that carries no producers, as in version 1
    -> BundleTransaction
    -> ConwayTx
    -> [Text]
netFlowLines names resolution entry tx =
    case resolution >>= flowWith of
        Nothing ->
            [ "  net flow by owner: cannot be computed, the bundle does not carry the outputs this transaction spends"
            ]
        Just flow -> "  net flow by owner:" : flowRows names flow
  where
    flowWith known =
        netFlow
            (resolvedOutputs known (bundleTxIdentity entry))
            (tx ^. bodyTxL)

-- | The rows of a flow, and the note on tokens when one of them names one.
flowRows :: Names -> NetFlow -> [Text]
flowRows names flow =
    concatMap (ownerRows names) (owners flow)
        <> depositRows flow
        <> mintRows (mint flow)
        <> differenceRows flow
        <> [ "    token names are as the token writes them and units are raw: neither the name nor a decimal scale is verified"
           | namesAToken
           ]
  where
    namesAToken =
        any (holdsTokens . spent) (owners flow)
            || any (holdsTokens . received) (owners flow)
            || not (Map.null (mint flow))
            || not (Map.null (unaccountedTokens flow))
    holdsTokens = not . Map.null . tokens

{- | An owner's row: its net ADA, its name and whether it pays the fee;
under it both ADA amounts when it spends and receives ADA, and one row for
each token it spends or receives.
-}
ownerRows :: Names -> OwnerFlow -> [Text]
ownerRows names flow =
    ("    " <> change <> "  " <> ownerName names flow <> payer)
        : [ "      ADA: spends "
            <> ada (spent flow)
            <> ", receives "
            <> ada (received flow)
          | lovelaces (spent flow) > 0
          , lovelaces (received flow) > 0
          ]
            <> map
                tokenRow
                (Map.keys (tokens (spent flow) <> tokens (received flow)))
  where
    change = case netAda flow of
        0 -> "no net change in ADA"
        net -> signedAdaText net <> " ADA"
    payer = if feePayer flow then " (fee payer)" else ""
    ada = adaText . Coin . lovelaces
    tokenRow asset =
        "      token " <> assetIdText asset <> ": " <> quantity
      where
        out = Map.findWithDefault 0 asset (tokens (spent flow))
        back = Map.findWithDefault 0 asset (tokens (received flow))
        amounts =
            " (spends "
                <> groupedText out
                <> " units, receives "
                <> groupedText back
                <> " units)"
        quantity
            | out == back = "no net change" <> amounts
            | out > 0 && back > 0 = unitsText (back - out) <> amounts
            | otherwise = unitsText (back - out)

{- | An owner as a row names it: the name of its payment credential, or its
first address when it has none; the number of its addresses when it has
more than one. A reward account is the rewards of its stake credential.
-}
ownerName :: Names -> OwnerFlow -> Text
ownerName names flow = case owner flow of
    ByronOwner address -> addressNamed names address
    RewardOwner account -> rewardsNamed names account
    PaymentOwner _ -> foldMap named (listToMaybe (addresses flow))
  where
    named first =
        ownerNamed names first <> several (length (addresses flow))
    several n
        | n > 1 = " (" <> showT n <> " addresses)"
        | otherwise = ""

-- | The rows of the deposits the body states the ledger holds and returns.
depositRows :: NetFlow -> [Text]
depositRows flow =
    [ row (heldDeposits flow) "deposits held by the ledger"
    | heldDeposits flow /= 0
    ]
        <> [ row
            (negate (returnedDeposits flow))
            "deposits returned by the ledger"
           | returnedDeposits flow /= 0
           ]
  where
    row amount what =
        "    " <> signedAdaText amount <> " ADA  " <> what

-- | A row for each token the body mints or burns.
mintRows :: Map (PolicyID, AssetName) Integer -> [Text]
mintRows minted =
    [ "    "
        <> (if quantity > 0 then "minted" else "burned")
        <> " token "
        <> assetIdText asset
        <> ": "
        <> unitsText quantity
    | (asset, quantity) <- Map.toList minted
    ]

{- | What does not add up: the ADA, said as deposits or refunds the body
does not state when a certificate can hide one, and each token.
-}
differenceRows :: NetFlow -> [Text]
differenceRows flow =
    [adaRow | unaccounted flow /= 0]
        <> [ "    does not balance: "
            <> unitsText quantity
            <> " of token "
            <> assetIdText asset
            <> refused
           | (asset, quantity) <- Map.toList (unaccountedTokens flow)
           ]
  where
    difference = signedAdaText (unaccounted flow) <> " ADA"
    refused = " unaccounted, the ledger would refuse it"
    adaRow
        | hidesDeposit flow =
            "    "
                <> difference
                <> "  deposits or refunds the transaction does not state"
        | otherwise = "    does not balance: " <> difference <> refused

-- | A signed raw quantity with its unit.
unitsText :: Integer -> Text
unitsText quantity = signedText quantity <> " units"

{- | A token by its whole asset id, policy and name in hex, followed by its
name in quotes when that is printable ASCII.
-}
assetIdText :: (PolicyID, AssetName) -> Text
assetIdText (PolicyID (ScriptHash policy), AssetName short) =
    hexBytes (hashToBytes policy)
        <> "."
        <> hexBytes bytes
        <> foldMap quoted (printableName bytes)
  where
    bytes = SBS.fromShort short
    -- a quote or a backslash in the name cannot end the quoted name
    quoted name = " \"" <> T.concatMap escaped name <> "\""
    escaped c
        | c == '"' || c == '\\' = T.pack ['\\', c]
        | otherwise = T.singleton c

{- | The name of an asset as text: its bytes, after a CIP-67 label when they
start with a valid one, if there are any and all are printable ASCII.
-}
printableName :: ByteString -> Maybe Text
printableName bytes
    | not (BS.null name) && BS.all printable name =
        Just (TE.decodeLatin1 name)
    | otherwise = Nothing
  where
    name = if startsWithLabel bytes then BS.drop 4 bytes else bytes
    printable byte = byte >= 0x20 && byte <= 0x7e

{- | Whether the bytes start with a CIP-67 label: a zero half byte, the two
bytes of the label, their check byte and a zero half byte.
-}
startsWithLabel :: ByteString -> Bool
startsWithLabel bytes = case BS.unpack (BS.take 4 bytes) of
    [a, b, c, d] ->
        a .&. 0xf0 == 0
            && d .&. 0x0f == 0
            && crc8
                [ a `shiftL` 4 .|. b `shiftR` 4
                , b `shiftL` 4 .|. c `shiftR` 4
                ]
                == c `shiftL` 4 .|. d `shiftR` 4
    _ -> False

-- | CRC-8 with the polynomial 0x07 and a zero start, as CIP-67 uses it.
crc8 :: [Word8] -> Word8
crc8 = foldl next 0
  where
    next check byte = iterate step (check `xor` byte) !! 8
    step check
        | testBit check 7 = check `shiftL` 1 `xor` 0x07
        | otherwise = check `shiftL` 1

{- | When the transaction may be included: each bound of its validity as a
UTC date where the network's slot times are known, the upper one excluded.
-}
validityLines :: Word32 -> ConwayTx -> [Text]
validityLines magic tx =
    [ "  valid from: "
        <> maybe "any time" (bound "" "inclusive") (stated from)
    , "  valid until: "
        <> maybe "no deadline" (bound "before " "exclusive") (stated to)
    ]
  where
    ValidityInterval from to = tx ^. bodyTxL . vldtTxBodyL
    stated = \case
        SNothing -> Nothing
        SJust slot -> Just slot
    bound word which slot@(SlotNo number) =
        word <> case slotTime magic slot of
            Just time ->
                dateText time
                    <> " (slot "
                    <> showT number
                    <> ", "
                    <> which
                    <> ")"
            Nothing ->
                "slot "
                    <> showT number
                    <> " ("
                    <> which
                    <> "; the date cannot be established offline on a development network)"
    dateText = T.pack . formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S UTC"

{- | The sections of a transaction, in the order the signer reads them:
what the lines say is computed from the decoded transaction, the bundle's
resolution of the references it makes, and the names of the view.
-}
transactionSections
    :: Maybe RuleSetPackage
    -> Names
    -> Resolution
    -> BundleTransaction
    -> ConwayTx
    -> [Text]
transactionSections rules names resolution entry tx =
    metadataSection tx
        <> requiredSignersSection
        <> referencesSection "inputs" (toList (body ^. inputsTxBodyL))
        <> referencesSection
            "collateral inputs"
            (toList (body ^. collateralInputsTxBodyL))
        <> totalCollateralSection body
        <> collateralReturnSection
        <> referenceInputsSection
        <> certificatesSection names (toList (body ^. certsTxBodyL))
        <> withdrawalsSection names (body ^. withdrawalsTxBodyL)
        <> witnessScriptsSection names tx
        <> redeemersSection
            rules
            names
            resolved
            body
            (tx ^. witsTxL . rdmrsTxWitsL)
  where
    body = tx ^. bodyTxL
    resolved = resolvedOutputs resolution (bundleTxIdentity entry)
    referencesSection name = referencesUnder name ""
    referenceInputsSection =
        referencesUnder
            "reference inputs"
            " (read, not spent)"
            (toList (body ^. referenceInputsTxBodyL))
    referencesUnder name said refs = case refs of
        [] -> ["  " <> name <> ": none"]
        _ ->
            ("  " <> name <> ": " <> count refs <> said)
                : [ "    " <> referenceText ref <> row ref
                  | ref <- refs
                  ]
    row ref = case Map.lookup ref resolved of
        Nothing -> ": unresolved"
        Just out -> " " <> outputText names out
    totalCollateralSection b = case b ^. totalCollateralTxBodyL of
        SNothing -> ["  total collateral: none"]
        SJust total -> ["  total collateral: " <> adaAmount total]
    requiredSignersSection =
        case Set.toAscList (body ^. reqSignerHashesTxBodyL) of
            [] -> ["  required signers: none"]
            signers ->
                ("  required signers: " <> count signers)
                    : [ "    "
                        <> requiredSignerNamed names (hashToBytes hash)
                      | KeyHash hash <- signers
                      ]
    collateralReturnSection = case body ^. collateralReturnTxBodyL of
        SNothing -> ["  collateral return: none"]
        SJust out ->
            ("  collateral return: " <> outputText names out)
                : ( outputDatumLines rules tx out
                        <> outputScriptLines names out
                  )

{- | The row under an output, or under the collateral return, that carries
a reference script: the script's hash, its name when it has one, its
language and its size in bytes as the ledger counts it. An output with no
reference script has no row.
-}
outputScriptLines :: Names -> TxOut ConwayEra -> [Text]
outputScriptLines names out = case out ^. referenceScriptTxOutL of
    SNothing -> []
    SJust script ->
        [ "    reference script: "
            <> scriptText names script
            <> ", "
            <> showT (originalBytesSize script)
            <> " bytes"
        ]

-- | A script by its hash, its name when it has one, and its language.
scriptText :: Names -> Script ConwayEra -> Text
scriptText names script =
    hexBytes bytes
        <> scriptLabel names bytes
        <> " "
        <> languageText script
  where
    bytes = scriptHashBytes script

-- | The hash of a script, as the ledger computes it.
scriptHashBytes :: Script ConwayEra -> ByteString
scriptHashBytes script = case hashScript @ConwayEra script of
    ScriptHash hash -> hashToBytes hash

-- | The language of a script, spelled as the view spells it.
languageText :: Script ConwayEra -> Text
languageText = \case
    NativeScript _ -> "native"
    PlutusScript (ConwayPlutusV1 _) -> "Plutus V1"
    PlutusScript (ConwayPlutusV2 _) -> "Plutus V2"
    PlutusScript (ConwayPlutusV3 _) -> "Plutus V3"

{- | The certificates of the body, in the order of the body, each with its
index (the one a redeemer's @certifying@ points at), its kind, the credential
or pool it is about with its name, and the deposit,
refund, pool or DRep it carries.
-}
certificatesSection :: Names -> [TxCert ConwayEra] -> [Text]
certificatesSection names = \case
    [] -> ["  certificates: none"]
    certs ->
        ("  certificates: " <> count certs)
            : [ "    " <> showT ix <> ": " <> certificateText names cert
              | (ix, cert) <- zip [0 :: Int ..] certs
              ]

certificateText :: Names -> TxCert ConwayEra -> Text
certificateText names cert = kind <> rest
  where
    (kind, rest) = certificateParts names cert

{- | A certificate in two parts: its kind, as a redeemer that points at it
says it, and what follows the kind on its row, with the space that joins
them.
-}
certificateParts :: Names -> TxCert ConwayEra -> (Text, Text)
certificateParts names = \case
    -- a pool certificate is a registration or a retirement; the ledger's
    -- type for it is not exported to this package, so the two are matched
    -- by their synonyms and the last alternative of the constructor is
    -- the one nothing reaches
    RegPoolTxCert params ->
        ("pool registration", " " <> poolNamed names (sppId params))
    RetirePoolTxCert pool (EpochNo epoch) ->
        ( "pool retirement"
        , " " <> poolNamed names pool <> ", epoch " <> showT epoch
        )
    ConwayTxCertPool _ -> ("pool certificate", "")
    ConwayTxCertDeleg cert -> case cert of
        ConwayRegCert credential deposit ->
            ( "registration"
            , " "
                <> staking credential
                <> foldMap ((", deposit " <>) . adaAmount) (strictMaybe deposit)
            )
        ConwayUnRegCert credential refund ->
            ( "deregistration"
            , " "
                <> staking credential
                <> foldMap ((", refund " <>) . adaAmount) (strictMaybe refund)
            )
        ConwayDelegCert credential delegatee ->
            ( "delegation"
            , " " <> staking credential <> ", " <> delegateeText delegatee
            )
        ConwayRegDelegCert credential delegatee deposit ->
            ( "registration and delegation"
            , " "
                <> staking credential
                <> ", deposit "
                <> adaAmount deposit
                <> ", "
                <> delegateeText delegatee
            )
    ConwayTxCertGov cert -> case cert of
        ConwayRegDRep credential deposit _ ->
            ( "DRep registration"
            , " "
                <> credentialNamed names drepKinds credential
                <> ", deposit "
                <> adaAmount deposit
            )
        ConwayUnRegDRep credential refund ->
            ( "DRep deregistration"
            , " "
                <> credentialNamed names drepKinds credential
                <> ", refund "
                <> adaAmount refund
            )
        ConwayUpdateDRep credential _ ->
            ( "DRep update"
            , " " <> credentialNamed names drepKinds credential
            )
        ConwayAuthCommitteeHotKey cold hot ->
            ( "committee hot key authorization"
            , " cold "
                <> credentialNamed names coldKinds cold
                <> ", hot "
                <> credentialNamed names hotKinds hot
            )
        ConwayResignCommitteeColdKey cold _ ->
            ( "committee cold key resignation"
            , " " <> credentialNamed names coldKinds cold
            )
  where
    staking = credentialNamed names ("StakeKey", "StakeScript")
    drepKinds = ("DRepKey", "DRepScript")
    coldKinds = ("CommitteeColdKey", "CommitteeColdScript")
    hotKinds = ("CommitteeHotKey", "CommitteeHotScript")
    strictMaybe = \case
        SNothing -> Nothing
        SJust x -> Just x
    delegateeText = \case
        DelegStake pool -> "to pool " <> poolNamed names pool
        DelegVote drep -> "to DRep " <> drepText drep
        DelegStakeVote pool drep ->
            "to pool " <> poolNamed names pool <> ", to DRep " <> drepText drep
    drepText = \case
        DRepKeyHash hash ->
            credentialNamed names drepKinds (KeyHashObj hash)
        DRepScriptHash hash ->
            credentialNamed names drepKinds (ScriptHashObj hash)
        DRepAlwaysAbstain -> "always abstain"
        DRepAlwaysNoConfidence -> "always no confidence"

-- | An amount of lovelace as a row shows it, in ADA.
adaAmount :: Coin -> Text
adaAmount amount = adaText amount <> " ADA"

{- | The withdrawals of the body, each by its reward address, the name of
the stake credential of the address, and the amount taken.
-}
withdrawalsSection :: Names -> Withdrawals -> [Text]
withdrawalsSection names (Withdrawals entries) =
    case Map.toAscList entries of
        [] -> ["  withdrawals: none"]
        rows ->
            ("  withdrawals: " <> count rows)
                : [ "    "
                    <> accountNamed names account
                    <> " "
                    <> adaAmount amount
                  | (account, amount) <- rows
                  ]

{- | The scripts of the witness set, each by hash, name and language, in
the order of their hashes. The hash is the one the ledger computes for the
script, not the key the witness set files it under.
-}
witnessScriptsSection :: Names -> ConwayTx -> [Text]
witnessScriptsSection names tx =
    case sortOn scriptHashBytes (Map.elems (tx ^. witsTxL . scriptTxWitsL)) of
        [] -> ["  witness scripts: none"]
        scripts ->
            ("  witness scripts: " <> count scripts)
                : ["    " <> scriptText names script | script <- scripts]

{- | The redeemers the transaction carries, as carried: the purpose and the
item the redeemer points at, found in the body by the index the ledger
gives it, the data and the execution units. They are not checked against
the script integrity hash, and the line says so.

A reward account is followed by its name, as on every row. With a rule
set package a line says more of what it drives: the name of the address
of a spent input or of a policy when there is one, the word @unresolved@
for an input the bundle does not resolve, the kind of a certificate, the
voter. And when
the blueprint of the script the ledger runs for the purpose decodes the
data, the data is shown by the names of the blueprint's fields, as a typed
datum is; data it does not decode is shown as carried, followed by a line
saying so.
-}
redeemersSection
    :: Maybe RuleSetPackage
    -> Names
    -> Map TxIn (TxOut ConwayEra)
    -> TxBody TopTx ConwayEra
    -> Redeemers ConwayEra
    -> [Text]
redeemersSection rules names resolved body redeemers =
    case Map.toAscList (unRedeemers redeemers) of
        [] -> ["  redeemers: none"]
        entries ->
            ( "  redeemers: "
                <> count entries
                <> " (shown as carried, not checked against the script integrity hash)"
            )
                : concatMap row entries
  where
    row (purpose, (datum, ExUnits mem steps)) =
        ( "    "
            <> drivenText item
            <> ": "
            <> shown
            <> " (mem "
            <> showT mem
            <> ", steps "
            <> showT steps
            <> ")"
        )
            : ["    redeemer does not match the blueprint of its script" | mismatch]
      where
        item = driven purpose
        (shown, mismatch) = case (rules, drivenScript item) of
            (Just package, Just (kind, hash)) ->
                shownBy
                    ( decodeRedeemerForPurpose
                        (packageBlueprints package)
                        kind
                        hash
                        datum
                    )
                    datum
            _ -> (dataText datum, False)
    detailed = isJust rules
    -- what a line says beyond the item, only under a rule set
    detail text = if detailed then text else ""
    inputs = Set.toAscList (body ^. inputsTxBodyL)
    MultiAsset minted = body ^. mintTxBodyL
    policies = Map.keys minted
    accounts = Map.keys (unWithdrawals (body ^. withdrawalsTxBodyL))
    certificates = toList (body ^. certsTxBodyL)
    VotingProcedures votings = body ^. votingProceduresTxBodyL
    voters = Map.keys votings
    proposals = toList (body ^. proposalProceduresTxBodyL)
    nth ix items = listToMaybe (drop (fromIntegral ix) items)
    indexed word ix = word <> " " <> showT ix
    index word ix = Driven (indexed word ix) Nothing
    driven = \case
        ConwaySpending (AsIx ix) -> case nth ix inputs of
            Nothing -> index "spend index" ix
            Just ref -> case Map.lookup ref resolved of
                Nothing ->
                    Driven
                        ("spend " <> referenceText ref <> detail " unresolved")
                        Nothing
                Just out ->
                    Driven
                        ( "spend "
                            <> referenceText ref
                            <> detail (spentLabel names (out ^. addrTxOutL))
                        )
                        ( (,) Spend
                            <$> paymentScript (out ^. addrTxOutL)
                        )
        ConwayMinting (AsIx ix) -> case nth ix policies of
            Nothing -> index "mint index" ix
            Just (PolicyID hash@(ScriptHash bytes)) ->
                Driven
                    ( "mint "
                        <> hexBytes (hashToBytes bytes)
                        <> detail (policyLabel names (hashToBytes bytes))
                    )
                    (Just (Mint, hash))
        ConwayRewarding (AsIx ix) -> case nth ix accounts of
            Nothing -> index "reward index" ix
            Just account@(AccountAddress _ (AccountId credential)) ->
                Driven
                    ("reward " <> accountNamed names account)
                    ((,) Reward <$> credentialScript credential)
        ConwayCertifying (AsIx ix) -> case nth ix certificates of
            Nothing -> index "certifying" ix
            Just cert ->
                Driven
                    ( indexed "certifying" ix
                        <> detail (" " <> fst (certificateParts names cert))
                    )
                    ((,) Cert <$> getScriptWitnessTxCert cert)
        ConwayVoting (AsIx ix) -> case nth ix voters of
            Nothing -> index "voting" ix
            Just voter ->
                Driven
                    ( indexed "voting" ix
                        <> detail (" " <> voterText names voter)
                    )
                    ((,) Vote <$> voterScript voter)
        ConwayProposing (AsIx ix) -> case nth ix proposals of
            Nothing -> index "proposing" ix
            Just proposal ->
                Driven
                    (indexed "proposing" ix)
                    ((,) Propose <$> guardrailScript (pProcGovAction proposal))

{- | What a redeemer drives: what its line calls it, and the script the
ledger runs for it, with the purpose it runs it for.
-}
data Driven = Driven
    { drivenText :: Text
    , drivenScript :: Maybe (RdmrPurpose, ScriptHash)
    }

-- | The script of a payment credential, when it is one.
paymentScript :: Addr -> Maybe ScriptHash
paymentScript = \case
    Addr _ credential _ -> credentialScript credential
    AddrBootstrap{} -> Nothing

-- | The script of a credential, when it is one.
credentialScript :: Credential r -> Maybe ScriptHash
credentialScript = \case
    ScriptHashObj hash -> Just hash
    KeyHashObj _ -> Nothing

-- | The script a voter runs, when its credential is one.
voterScript :: Voter -> Maybe ScriptHash
voterScript = \case
    CommitteeVoter credential -> credentialScript credential
    DRepVoter credential -> credentialScript credential
    StakePoolVoter _ -> Nothing

{- | The script that guards a governance action: the guardrail of a
parameter change and of a treasury withdrawal, none for the other actions.
-}
guardrailScript :: GovAction ConwayEra -> Maybe ScriptHash
guardrailScript = \case
    ParameterChange _ _ (SJust hash) -> Just hash
    TreasuryWithdrawals _ (SJust hash) -> Just hash
    _ -> Nothing

{- | A voter by its kind and its credential, with the credential's name, as
the certificates spell the same credentials.
-}
voterText :: Names -> Voter -> Text
voterText names = \case
    CommitteeVoter credential ->
        "committee hot "
            <> credentialNamed
                names
                ("CommitteeHotKey", "CommitteeHotScript")
                credential
    DRepVoter credential ->
        "DRep " <> credentialNamed names ("DRepKey", "DRepScript") credential
    StakePoolVoter pool -> "stake pool " <> poolNamed names pool

{- | Plutus data as it was carried, spelled from its encoding: a
constructor with its tag and its fields in brackets, a list in brackets,
a map in braces as @key: value@ pairs, integers in decimal and byte
strings as @0x@ and hex. An empty list and an empty map are shown.
-}
dataText :: Data ConwayEra -> Text
dataText datum = maybe unreadable termText (datumTerm datum)
  where
    unreadable = "(unreadable plutus data)"
    termText = \case
        TTagged tag fields
            | Just items <- listOf fields
            , Just constr <- constructorOf tag ->
                "Constr " <> showT constr <> " " <> bracketed items
            | tag == 102
            , Just [tagTerm, fieldsTerm] <- listOfTerms fields
            , Just constr <- integerOf tagTerm
            , Just items <- listOf fieldsTerm ->
                "Constr " <> showT constr <> " " <> bracketed items
            | tag == 2
            , Just n <- bytesOf fields ->
                showT (bigEndian n)
            | tag == 3
            , Just n <- bytesOf fields ->
                showT (negate (bigEndian n) - 1)
        TInt n -> showT n
        TInteger n -> showT n
        TBytes bytes -> "0x" <> hexBytes bytes
        TBytesI bytes -> "0x" <> hexBytes (BL.toStrict bytes)
        TList items -> bracketed (map termText items)
        TListI items -> bracketed (map termText items)
        TMap entries -> braced entries
        TMapI entries -> braced entries
        _ -> unreadable
    braced entries =
        "{"
            <> T.intercalate
                ", "
                [termText k <> ": " <> termText v | (k, v) <- entries]
            <> "}"
    bracketed items = "[" <> T.intercalate ", " items <> "]"
    listOf term = map termText <$> listOfTerms term
    bytesOf = \case
        TBytes bytes -> Just bytes
        TBytesI bytes -> Just (BL.toStrict bytes)
        _ -> Nothing
    bigEndian = BS.foldl' (\acc byte -> acc * 256 + toInteger byte) 0

-- | The terms of a datum as it was carried, read back from its encoding.
datumTerm :: Data ConwayEra -> Maybe Binary.Term
datumTerm datum =
    either
        (const Nothing)
        Just
        ( decodeFull'
            (eraProtVerHigh @ConwayEra)
            (serialize' (eraProtVerHigh @ConwayEra) datum)
        )

{- | The index of the constructor a datum is, spelled the way
'dataText' spells it; nothing for a datum that is not a constructor.
-}
constructorIndex :: Data ConwayEra -> Maybe Integer
constructorIndex datum =
    datumTerm datum >>= \case
        TTagged tag fields
            | Just _ <- listOfTerms fields
            , Just constr <- constructorOf tag ->
                Just constr
            | tag == 102
            , Just [tagTerm, _] <- listOfTerms fields ->
                integerOf tagTerm
        _ -> Nothing

-- | The integer a term is.
integerOf :: Binary.Term -> Maybe Integer
integerOf = \case
    TInt n -> Just (toInteger n)
    TInteger n -> Just n
    _ -> Nothing

-- | The items of a term that is a list.
listOfTerms :: Binary.Term -> Maybe [Binary.Term]
listOfTerms = \case
    TList items -> Just items
    TListI items -> Just items
    _ -> Nothing

-- | The constructor index of a compact constructor tag.
constructorOf :: Word64 -> Maybe Integer
constructorOf tag
    | tag >= 121 && tag <= 127 = Just (toInteger tag - 121)
    | tag >= 1280 && tag <= 1400 = Just (toInteger tag - 1280 + 7)
    | otherwise = Nothing

-- | A count as text.
count :: [a] -> Text
count = showT . length

showT :: (Show a) => a -> Text
showT = T.pack . show

-- | A reference as @txid#index@.
referenceText :: TxIn -> Text
referenceText (TxIn (TxId hash) (TxIx ix)) =
    T.pack (hexText (hashToBytes (extractHash hash)))
        <> "#"
        <> showT ix

{- | An output as a row spells it: its address with its name and mark, its
ADA and its number of assets.
-}
outputText :: Names -> TxOut ConwayEra -> Text
outputText names out =
    addressNamed names (out ^. addrTxOutL)
        <> " "
        <> adaAmount amount
        <> ", "
        <> assetsText value
  where
    value@(MaryValue amount _) = out ^. valueTxOutL

{- | The lines that stand for the inputs of a transaction whose outputs the
graph cannot hold: for each, the reference, the Byron address as the view
spells it for an output, and what the output holds, from the resolution.
They do not depend on the graph of the transaction being buildable.
-}
byronInputLines
    :: Names -> Resolution -> BundleTransaction -> [Text]
byronInputLines names resolution transaction =
    [ "input "
        <> referenceText ref
        <> ": Byron address "
        <> addressNamed names address
        <> ", "
        <> T.intercalate ", " (held out)
    | (ref, out) <-
        Map.toList
            (resolvedOutputs resolution (bundleTxIdentity transaction))
    , let address = out ^. addrTxOutL
    , AddrBootstrap{} <- [address]
    ]
  where
    held out =
        let MaryValue lovelace assets = out ^. valueTxOutL
        in  adaAmount lovelace
                : [ showT amount
                    <> " "
                    <> hexBytes (hashToBytes hash)
                    <> "."
                    <> hexBytes (SBS.fromShort name)
                  | (PolicyID (ScriptHash hash), AssetName name, amount) <-
                        flattenMultiAsset assets
                  ]

{- | The lines under an output that say what its datum is, each indented
below the row of the output: nothing for an output with no datum; for an
inline datum its contents; for a datum given by hash the hash, and the
datum of the transaction's witnesses when they carry it, marked as taken
from them.

A datum is shown as the redeemers are, as raw plutus data, unless the
rule set package has a blueprint for the script at the output's address
and the blueprint decodes the datum: then it is shown by the names the
blueprint gives its fields, with the constructor index the datum has. A
datum the blueprint does not decode is shown raw, with one line saying
so. The names a blueprint gives pass through the terminal-safe filter and
have no tab; bytes are hex.
-}
outputDatumLines
    :: Maybe RuleSetPackage
    -> ConwayTx
    -> TxOut ConwayEra
    -> [Text]
outputDatumLines rules tx out = case out ^. datumTxOutL of
    NoDatum -> []
    Datum binary -> datumLines "datum" (binaryDataToData binary)
    DatumHash hash ->
        ("    datum hash: " <> hexBytes (hashToBytes (extractHash hash)))
            : foldMap
                (datumLines "datum (from the witnesses)")
                (Map.lookup hash carried)
  where
    TxDats carried = tx ^. witsTxL . datsTxWitsL
    blueprints = maybe [] packageBlueprints rules
    datumLines label datum =
        let (shown, mismatch) =
                shownBy (decodeDatumForOutput blueprints out datum) datum
        in  line label shown
                : ["    datum does not match the blueprint of its script" | mismatch]
    line label rest = "    " <> label <> ": " <> rest

{- | Data as its blueprint decodes it, or as carried when the blueprint has
none or does not decode it; and whether a blueprint was found that does not
decode it.
-}
shownBy :: BlueprintDecodeResult -> Data ConwayEra -> (Text, Bool)
shownBy result datum = case result of
    NoBlueprintRegistered -> (dataText datum, False)
    Decoded value _ -> (typedText datum value, False)
    DecodeFailed _ -> (dataText datum, True)

{- | A datum a blueprint decoded: the constructor index the datum has, then
the fields as the decoder gives them, by name and in the decoder's order.
-}
typedText :: Data ConwayEra -> OpenValue -> Text
typedText datum value = case (constructorIndex datum, value) of
    (Just index, OpenObject _) ->
        "Constr " <> showT index <> " " <> openText value
    _ -> openText value
  where
    openText = \case
        OpenObject fields ->
            "{"
                <> T.intercalate
                    ", "
                    [ plain name <> ": " <> openText field
                    | (name, field) <- Map.toAscList fields
                    ]
                <> "}"
        OpenArray items ->
            "[" <> T.intercalate ", " (map openText items) <> "]"
        OpenInteger n -> showT n
        OpenText text -> plain text
        OpenBytes hex -> "0x" <> plain hex
    -- a tab would move the columns of the line it is in
    plain = T.map (\c -> if c == '\t' then ' ' else c) . visible

-- * Metadata

-- | The metadata line or lines of a transaction.
metadataSection :: ConwayTx -> [Text]
metadataSection tx = case (committed, carried) of
    (SNothing, SNothing) -> ["  metadata: none"]
    (SJust wanted, SNothing) ->
        [ "  metadata: not carried, but the body commits to auxiliary data hash "
            <> hexBytes wanted
        ]
    (SNothing, SJust (_, actual)) ->
        [ "  metadata: carried, but the body commits to none (the data carried hashes to "
            <> hexBytes actual
            <> ")"
        ]
    (SJust wanted, SJust (entries, actual))
        | wanted == actual ->
            if Map.null entries
                then
                    [ "  metadata: committed by the body (auxiliary data hash "
                        <> hexBytes wanted
                        <> "), carrying no metadata"
                    ]
                else
                    ( "  metadata: committed by the body (auxiliary data hash "
                        <> hexBytes wanted
                        <> ")"
                    )
                        : concat
                            [ metadatumLines (showT label) value
                            | (label, value) <- Map.toAscList entries
                            ]
        | otherwise ->
            [ "  metadata: not the transaction's: the body commits to auxiliary data hash "
                <> hexBytes wanted
                <> ", the data carried hashes to "
                <> hexBytes actual
            ]
  where
    committed =
        fmap
            (hashToBytes . extractHash . unTxAuxDataHash)
            (tx ^. bodyTxL . auxDataHashTxBodyL)
    carried =
        fmap
            ( \aux ->
                ( aux ^. metadataTxAuxDataL
                , hashToBytes (extractHash (unTxAuxDataHash (hashTxAuxData aux)))
                )
            )
            (tx ^. auxDataTxL)

hexBytes :: ByteString -> Text
hexBytes = T.pack . hexText

{- | The lines of one metadatum at a path. A list whose items are all text
is one text, its items joined in order, with the number of items; every
text is passed through the terminal-safe filter.
-}
metadatumLines :: Text -> Metadatum -> [Text]
metadatumLines path = \case
    S text -> [line (visible text)]
    I n -> [line (showT n)]
    B bytes -> [line ("0x" <> hexBytes bytes)]
    List [] -> [line "[]"]
    List items
        | Just joined <- joinedText items -> [line joined]
        | otherwise ->
            concat
                [ metadatumLines (path <> "[" <> showT i <> "]") item
                | (i, item) <- zip [0 :: Int ..] items
                ]
    Map [] -> [line "{}"]
    Map entries ->
        concat
            [ metadatumLines (path <> "." <> keyText key) value
            | (key, value) <- entries
            ]
  where
    line rest = "    " <> path <> ": " <> rest

{- | A list whose items are all text, as one text with the number of items
it was joined from; nothing for any other list.
-}
joinedText :: [Metadatum] -> Maybe Text
joinedText items = do
    texts <- traverse textOf items
    pure $
        visible (T.concat texts)
            <> " (joined from "
            <> showT (length texts)
            <> (if length texts == 1 then " item)" else " items)")
  where
    textOf = \case
        S text -> Just text
        _ -> Nothing

{- | A metadatum used as a key, in a path: spelled as a value is, a list
of text joined and marked, any other list or map with its parts spelled
as keys are.
-}
keyText :: Metadatum -> Text
keyText = \case
    S text -> visible text
    I n -> showT n
    B bytes -> "0x" <> hexBytes bytes
    List [] -> "[]"
    List items
        | Just joined <- joinedText items -> joined
        | otherwise -> "[" <> T.intercalate ", " (map keyText items) <> "]"
    Map [] -> "{}"
    Map entries ->
        "{"
            <> T.intercalate
                ", "
                [keyText k <> ": " <> keyText v | (k, v) <- entries]
            <> "}"
