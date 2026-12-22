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
    , addressSpelling
    , assetsText
    , outputScriptLines

      -- * The names an overlay gives
    , labelText
    , overlayNames
    ) where

import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Address
    ( AccountAddress (..)
    , AccountId (..)
    , Addr (..)
    , Withdrawals (..)
    , serialiseAccountAddress
    , serialiseAddr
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
    , Network (..)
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
import Cardano.Tx.RuleSet (PackageOverlay (..), RuleSetPackage (..))
import Cardano.Tx.Shacl
    ( Literal (..)
    , Term (Iri, Lit)
    , Triple (..)
    )
import Cardano.Tx.Shacl.Rdf (rdfType)
import Cardano.Wallet.Tools.Ledger.Address (addressText)
import Cardano.Wallet.Tools.Ledger.Amount
    ( adaText
    , groupedText
    , signedAdaText
    , signedText
    )
import Cardano.Wallet.Tools.Ledger.Bundle (BundleTransaction (..))
import Cardano.Wallet.Tools.Ledger.Envelope (hexText)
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
import Codec.Binary.Bech32 qualified as Bech32
import Data.Bits (shiftL, shiftR, testBit, xor, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Short qualified as SBS
import Data.Foldable (toList)
import Data.List (nub, sort, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Word (Word32, Word64, Word8)
import Lens.Micro ((^.))

type ConwayTx = Tx TopTx ConwayEra

-- | An address as bech32 text, or as @byron:@ and hex for a Byron address.
addressSpelling :: Addr -> Text
addressSpelling address = case address of
    Addr{} -> addressText address
    AddrBootstrap{} ->
        "byron:" <> T.pack (hexText (serialiseAddr address))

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
    :: Maybe RuleSetPackage
    -> Maybe Resolution
    -- ^ nothing for a bundle that carries no producers, as in version 1
    -> BundleTransaction
    -> ConwayTx
    -> [Text]
netFlowLines rules resolution entry tx =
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
    names = maybe Map.empty overlayNames (rules >>= packageOverlay)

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

{- | An owner as a row names it: the overlay's labels of its payment
credential, or its first address in full; the number of its addresses when
it has more than one. A reward account is the rewards of its stake label
or of its stake address.
-}
ownerName :: Names -> OwnerFlow -> Text
ownerName names flow = case owner flow of
    ByronOwner address -> addressSpelling address
    RewardOwner account@(AccountAddress _ (AccountId credential)) ->
        "rewards of "
            <> fromMaybe
                (accountText account)
                (labelsBare names (stakeKey credential))
    PaymentOwner _ -> foldMap named (listToMaybe (addresses flow))
  where
    named first =
        fromMaybe
            (addressSpelling first)
            (paymentCredential first >>= labelsBare names)
            <> several (length (addresses flow))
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
resolution of the references it makes, and the overlay of the rule set.
-}
transactionSections
    :: Maybe RuleSetPackage
    -> Resolution
    -> BundleTransaction
    -> ConwayTx
    -> [Text]
transactionSections rules resolution entry tx =
    metadataSection tx
        <> requiredSignersSection
        <> referencesSection "inputs" (toList (body ^. inputsTxBodyL))
        <> referencesSection
            "collateral inputs"
            (toList (body ^. collateralInputsTxBodyL))
        <> totalCollateralSection body
        <> collateralReturnSection
        <> referencesSection
            "reference inputs"
            (toList (body ^. referenceInputsTxBodyL))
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
    names = maybe Map.empty overlayNames (rules >>= packageOverlay)
    resolved = resolvedOutputs resolution (bundleTxIdentity entry)
    referencesSection name refs = case refs of
        [] -> ["  " <> name <> ": none"]
        _ ->
            ("  " <> name <> ": " <> count refs)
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
                        <> hexBytes bytes
                        <> keyLabelText names bytes
                      | KeyHash hash <- signers
                      , let bytes = hashToBytes hash
                      ]
    collateralReturnSection = case body ^. collateralReturnTxBodyL of
        SNothing -> ["  collateral return: none"]
        SJust out ->
            ("  collateral return: " <> outputText names out)
                : ( outputDatumLines rules tx out
                        <> referenceScriptLines names out
                  )

{- | The row under an output, or under the collateral return, that carries
a reference script: the script's hash, the label of an overlay entity that
declares the hash, its language and its size in bytes as the ledger counts
it. An output with no reference script has no row.
-}
outputScriptLines :: Maybe RuleSetPackage -> TxOut ConwayEra -> [Text]
outputScriptLines rules =
    referenceScriptLines
        (maybe Map.empty overlayNames (rules >>= packageOverlay))

referenceScriptLines :: Names -> TxOut ConwayEra -> [Text]
referenceScriptLines names out = case out ^. referenceScriptTxOutL of
    SNothing -> []
    SJust script ->
        [ "    reference script: "
            <> scriptText names script
            <> ", "
            <> showT (originalBytesSize script)
            <> " bytes"
        ]

-- | A script by its hash, the label an overlay gives the hash, and its language.
scriptText :: Names -> Script ConwayEra -> Text
scriptText names script =
    hexBytes bytes
        <> strictLabelsText (scriptLabels names bytes)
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

{- | The labels of the entities that declare the hash of a script, whatever
the use the overlay says the script is for: an address, a stake address, a
DRep, a committee member or a policy. A key of the same bytes names nothing.
-}
scriptLabels :: Names -> ByteString -> Maybe [Text]
scriptLabels names bytes =
    case sort . nub $
        concat
            [ Map.findWithDefault [] (kind, bytes) names
            | kind <- scriptKinds
            ] of
        [] -> Nothing
        labels -> Just labels
  where
    scriptKinds =
        [ "PaymentScript"
        , "StakeScript"
        , "DRepScript"
        , "CommitteeColdScript"
        , "CommitteeHotScript"
        , "Policy"
        ]

{- | The certificates of the body, in the order of the body, each with its
index (the one a redeemer's @certifying@ points at), its kind, the credential
or pool it is about with the label an overlay gives it, and the deposit,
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
        ("pool registration", " " <> poolText names (sppId params))
    RetirePoolTxCert pool (EpochNo epoch) ->
        ( "pool retirement"
        , " " <> poolText names pool <> ", epoch " <> showT epoch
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
                <> credentialText names drepKinds credential
                <> ", deposit "
                <> adaAmount deposit
            )
        ConwayUnRegDRep credential refund ->
            ( "DRep deregistration"
            , " "
                <> credentialText names drepKinds credential
                <> ", refund "
                <> adaAmount refund
            )
        ConwayUpdateDRep credential _ ->
            ( "DRep update"
            , " " <> credentialText names drepKinds credential
            )
        ConwayAuthCommitteeHotKey cold hot ->
            ( "committee hot key authorization"
            , " cold "
                <> credentialText names coldKinds cold
                <> ", hot "
                <> credentialText names hotKinds hot
            )
        ConwayResignCommitteeColdKey cold _ ->
            ( "committee cold key resignation"
            , " " <> credentialText names coldKinds cold
            )
  where
    staking = credentialText names ("StakeKey", "StakeScript")
    drepKinds = ("DRepKey", "DRepScript")
    coldKinds = ("CommitteeColdKey", "CommitteeColdScript")
    hotKinds = ("CommitteeHotKey", "CommitteeHotScript")
    strictMaybe = \case
        SNothing -> Nothing
        SJust x -> Just x
    delegateeText = \case
        DelegStake pool -> "to pool " <> poolText names pool
        DelegVote drep -> "to DRep " <> drepText drep
        DelegStakeVote pool drep ->
            "to pool " <> poolText names pool <> ", to DRep " <> drepText drep
    drepText = \case
        DRepKeyHash hash ->
            credentialText names drepKinds (KeyHashObj hash)
        DRepScriptHash hash ->
            credentialText names drepKinds (ScriptHashObj hash)
        DRepAlwaysAbstain -> "always abstain"
        DRepAlwaysNoConfidence -> "always no confidence"

-- | A pool by its id, with the label an overlay gives it.
poolText :: Names -> KeyHash r -> Text
poolText names (KeyHash hash) =
    hexBytes bytes
        <> strictLabelsText (Map.lookup ("PoolId", bytes) names)
  where
    bytes = hashToBytes hash

{- | A credential as @key@ or @script@ and its hash, with the label of an
entity that declares the bytes under the kind of that use.
-}
credentialText :: Names -> (Text, Text) -> Credential r -> Text
credentialText names (keyKind, scriptKind) = \case
    KeyHashObj (KeyHash hash) -> spelled "key " keyKind (hashToBytes hash)
    ScriptHashObj (ScriptHash hash) ->
        spelled "script " scriptKind (hashToBytes hash)
  where
    spelled word kind bytes =
        word
            <> hexBytes bytes
            <> strictLabelsText (Map.lookup (kind, bytes) names)

-- | An amount of lovelace as a row shows it, in ADA.
adaAmount :: Coin -> Text
adaAmount amount = adaText amount <> " ADA"

{- | The withdrawals of the body, each by its reward address, the label an
overlay gives the stake credential of the address, and the amount taken.
-}
withdrawalsSection :: Names -> Withdrawals -> [Text]
withdrawalsSection names (Withdrawals entries) =
    case Map.toAscList entries of
        [] -> ["  withdrawals: none"]
        rows ->
            ("  withdrawals: " <> count rows)
                : [ "    "
                    <> accountText account
                    <> accountLabel account
                    <> " "
                    <> adaAmount amount
                  | (account, amount) <- rows
                  ]
  where
    accountLabel (AccountAddress _ (AccountId credential)) =
        strictLabelsText (Map.lookup (stakeKey credential) names)

-- | The kind and the bytes under which an overlay declares a stake credential.
stakeKey :: Credential r -> (Text, ByteString)
stakeKey = \case
    KeyHashObj (KeyHash hash) -> ("StakeKey", hashToBytes hash)
    ScriptHashObj (ScriptHash hash) -> ("StakeScript", hashToBytes hash)

{- | The scripts of the witness set, each by hash, label and language, in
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

With a rule set package a line says more of what it drives: the label an
overlay gives the payment credential of a spent input, a policy or the
credential of a reward account, the word @unresolved@ for an input the
bundle does not resolve, the kind of a certificate, the voter. And when
the blueprint of the script the ledger runs for the purpose decodes the
data, the data is shown by the names of the blueprint's fields, as a typed
datum is; data it does not decode is shown as carried, followed by a line
saying so. With no rule set a line is what it always was.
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
                            <> detail (strictLabelText names (out ^. addrTxOutL))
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
                        <> detail
                            ( strictLabelsText
                                (Map.lookup ("Policy", hashToBytes bytes) names)
                            )
                    )
                    (Just (Mint, hash))
        ConwayRewarding (AsIx ix) -> case nth ix accounts of
            Nothing -> index "reward index" ix
            Just account@(AccountAddress _ (AccountId credential)) ->
                Driven
                    ( "reward "
                        <> accountText account
                        <> detail
                            (strictLabelsText (Map.lookup (stakeKey credential) names))
                    )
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

{- | A voter by its kind and its credential, with the label an overlay gives
the credential, as the certificates spell the same credentials.
-}
voterText :: Names -> Voter -> Text
voterText names = \case
    CommitteeVoter credential ->
        "committee hot "
            <> credentialText
                names
                ("CommitteeHotKey", "CommitteeHotScript")
                credential
    DRepVoter credential ->
        "DRep " <> credentialText names ("DRepKey", "DRepScript") credential
    StakePoolVoter pool -> "stake pool " <> poolText names pool

-- | A reward account as bech32 text, with the prefix of its network.
accountText :: AccountAddress -> Text
accountText account = case Bech32.humanReadablePartFromText prefix of
    Right hrp ->
        Bech32.encodeLenient
            hrp
            (Bech32.dataPartFromBytes (serialiseAccountAddress account))
    Left _ -> error "Ledger.SignView: the prefix is not a bech32 prefix"
  where
    prefix = case aaNetworkId account of
        Mainnet -> "stake"
        Testnet -> "stake_test"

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

{- | An output as a row spells it: its address, the label of the overlay
entity that declares the address's payment credential when there is one,
its ADA and its number of assets.
-}
outputText :: Names -> TxOut ConwayEra -> Text
outputText names out =
    addressSpelling address
        <> labelText names address
        <> " "
        <> adaAmount amount
        <> ", "
        <> assetsText value
  where
    address = out ^. addrTxOutL
    value@(MaryValue amount _) = out ^. valueTxOutL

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

-- * Names

{- | What an overlay declares: for the kind and the bytes of an identifier,
the labels of the entities that declare it. Keyed on kind and bytes, never
on the name of the identifier's node.
-}
type Names = Map (Text, ByteString) [Text]

-- | The labels of the entities that declare each identifier of the overlay.
overlayNames :: PackageOverlay -> Names
overlayNames overlay =
    Map.map (sort . nub) . Map.fromListWith (<>) $
        [ ((leaf, bytes), labels)
        | entity <- entities
        , let labels = literals entity (rdfs "label")
        , not (null labels)
        , identifier <- objects entity (cardano "hasIdentifier")
        , [leaf] <- [literals identifier (cardano "leafType")]
        , [hex] <- [literals identifier (cardano "bytesHex")]
        , Right bytes <- [B16.decode (TE.encodeUtf8 hex)]
        ]
  where
    statements = overlayTriples overlay
    entities =
        nub
            [ s
            | Triple s p o <- statements
            , p == rdfType
            , o == Iri (cardano "Entity")
            ]
    objects subject predicate =
        [ o
        | Triple s p o <- statements
        , s == subject
        , p == Iri predicate
        ]
    literals subject predicate =
        nub [literalLexical found | Lit found <- objects subject predicate]
    cardano =
        ( "https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#" <>
        )
    rdfs = ("http://www.w3.org/2000/01/rdf-schema#" <>)

-- | The kind and bytes of the payment credential of an address.
paymentCredential :: Addr -> Maybe (Text, ByteString)
paymentCredential = \case
    Addr _ (KeyHashObj (KeyHash hash)) _ ->
        Just ("PaymentKey", hashToBytes hash)
    Addr _ (ScriptHashObj (ScriptHash hash)) _ ->
        Just ("PaymentScript", hashToBytes hash)
    AddrBootstrap{} -> Nothing

-- | The label of the entity that declares a payment key, in parentheses.
keyLabelText :: Names -> ByteString -> Text
keyLabelText names bytes =
    labelsText (Map.lookup ("PaymentKey", bytes) names)

labelsText :: Maybe [Text] -> Text
labelsText = labelsTextWith visible

{- | The labels of a new row: control and format characters are replaced,
the tab too, which the filter of the older rows keeps.
-}
strictLabelsText :: Maybe [Text] -> Text
strictLabelsText = labelsTextWith strictVisible

-- | The terminal-safe filter of the new rows, which replaces the tab too.
strictVisible :: Text -> Text
strictVisible = T.map noTab . visible
  where
    noTab c = if c == '\t' then ' ' else c

{- | The labels of the entities that declare an identifier, joined, as a
new row writes them and without parentheses.
-}
labelsBare :: Names -> (Text, ByteString) -> Maybe Text
labelsBare names identifier = case Map.lookup identifier names of
    Just labels@(_ : _) ->
        Just (T.intercalate ", " (map strictVisible labels))
    _ -> Nothing

labelsTextWith :: (Text -> Text) -> Maybe [Text] -> Text
labelsTextWith filtered = \case
    Just labels@(_ : _) ->
        " (" <> T.intercalate ", " (map filtered labels) <> ")"
    _ -> ""

-- | The label an address's payment credential has in the overlay, in parentheses.
labelText :: Names -> Addr -> Text
labelText names address =
    labelsText (paymentCredential address >>= (`Map.lookup` names))

-- | The same label as a new row writes it: the filter of the new rows.
strictLabelText :: Names -> Addr -> Text
strictLabelText names address =
    strictLabelsText (paymentCredential address >>= (`Map.lookup` names))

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
