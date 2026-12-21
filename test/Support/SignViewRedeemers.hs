{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

{- |
Module      : Support.SignViewRedeemers
Description : Producers and oracles for the redeemer lines of the signer's view
License     : Apache-2.0

A redeemer line names what the redeemer drives and, when the rule set
package has a blueprint for the script the ledger runs, its fields by the
names of the blueprint. Everything the specs compare against is obtained
from a producer: the items a transaction drives are the ones the specs put
in the body, read back from the decoded body in the ledger's own order, the
field names are read from the blueprint file the package carries, the plutus
data is spelled by the oracle of "Support.SignView", and a voter is spelled
from the bytes the ledger holds for it. Nothing here calls the view under
test.
-}
module Support.SignViewRedeemers
    ( -- * What a transaction drives
      scriptBytes
    , withMints
    , withVotes
    , withProposals
    , guardedProposal

      -- * Redeemer data
    , matching
    , mismatching
    , typedAction
    , roleBlueprint
    , hostileRedeemerBlueprint
    , fieldTitles
    , units

      -- * Rule set packages
    , packageWith

      -- * The recorded checkpoint advance
    , keriPackage
    , recorded
    , advanceBlock
    , advanceRedeemer
    , mismatchedAdvance

      -- * Spelling
    , voterText
    , mismatchLine
    ) where

import Cardano.Crypto.Hash (hashFromBytes, hashToBytes)
import Cardano.Ledger.Address (AccountAddress (..), AccountId (..))
import Cardano.Ledger.Api.Tx (bodyTxL, txIdTx, witsTxL)
import Cardano.Ledger.Api.Tx.Body
    ( inputsTxBodyL
    , mintTxBodyL
    , proposalProceduresTxBodyL
    , votingProceduresTxBodyL
    )
import Cardano.Ledger.Api.Tx.Wits
    ( AsIx (..)
    , rdmrsTxWitsL
    , unRedeemers
    )
import Cardano.Ledger.BaseTypes
    ( Anchor (..)
    , Network (Testnet)
    , StrictMaybe (..)
    , textToUrl
    )
import Cardano.Ledger.Binary (decCBOR, decodeFullAnnotator)
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Conway.Governance
    ( GovAction (..)
    , GovActionId (..)
    , GovActionIx (..)
    , ProposalProcedure (..)
    , Vote (..)
    , Voter (..)
    , VotingProcedure (..)
    , VotingProcedures (..)
    )
import Cardano.Ledger.Conway.Scripts (ConwayPlutusPurpose (..))
import Cardano.Ledger.Core (emptyPParamsUpdate, eraProtVerHigh)
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Hashes (ScriptHash (..), unsafeMakeSafeHash)
import Cardano.Ledger.Keys (KeyHash (..))
import Cardano.Ledger.Mary.Value
    ( AssetName (..)
    , MultiAsset (..)
    , PolicyID (..)
    )
import Cardano.Ledger.Plutus.Data (getPlutusData)
import Cardano.Ledger.Plutus.ExUnits (ExUnits (..))
import Cardano.Ledger.TxIn (TxId (..), TxIn (..))
import Cardano.Tx.RuleSet (RuleSetPackage)
import Data.Aeson
    ( Value (..)
    , eitherDecodeFileStrict
    , encodeFile
    , object
    , (.=)
    )
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Lazy qualified as BL
import Data.Foldable (toList)
import Data.List (intercalate, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.OSet.Strict qualified as OSet
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word64, Word8)
import Lens.Micro ((&), (.~), (^.))
import PlutusCore.Data qualified as PLC
import Support.Ledger (ConwayTx, hexOf)
import Support.Rules
    ( RuleSpec (..)
    , fixtures
    , loaded
    , noRules
    , writeRuleSet
    )
import Support.SignView
    ( Declared
    , Purpose (Spend)
    , blocksOf
    , bundleView
    , namingRules
    , v2Bundle
    , withRedeemers
    )
import System.FilePath ((</>))

-- * What a transaction drives

-- | The 28 bytes of a script, all of the seed.
scriptBytes :: Word8 -> ByteString
scriptBytes = BS.replicate 28

-- | A script hash of the seed.
scriptHashOf :: Word8 -> ScriptHash
scriptHashOf seed =
    ScriptHash
        ( fromMaybe
            (error "Support.SignViewRedeemers: not a script hash")
            (hashFromBytes (scriptBytes seed))
        )

-- | The transaction minting one asset of the policy of each seed.
withMints :: [Word8] -> ConwayTx -> ConwayTx
withMints seeds tx =
    tx
        & bodyTxL . mintTxBodyL
            .~ MultiAsset
                ( Map.fromList
                    [ ( PolicyID (scriptHashOf seed)
                      , Map.singleton (AssetName mempty) 1
                      )
                    | seed <- seeds
                    ]
                )

-- | The transaction in which each of the voters votes once.
withVotes :: [Voter] -> ConwayTx -> ConwayTx
withVotes voters tx =
    tx
        & bodyTxL . votingProceduresTxBodyL
            .~ VotingProcedures
                ( Map.fromList
                    [ ( voter
                      , Map.singleton
                            (GovActionId (TxId actionHash) (GovActionIx 0))
                            (VotingProcedure VoteYes SNothing)
                      )
                    | voter <- voters
                    ]
                )
  where
    actionHash =
        unsafeMakeSafeHash
            ( fromMaybe
                (error "Support.SignViewRedeemers: not a hash")
                (hashFromBytes (BS.replicate 32 1))
            )

-- | The transaction proposing the actions, in the order given.
withProposals :: [ProposalProcedure ConwayEra] -> ConwayTx -> ConwayTx
withProposals proposals tx =
    tx
        & bodyTxL . proposalProceduresTxBodyL .~ OSet.fromFoldable proposals

{- | A proposal whose guardrail script is the one of the seed (a parameter
change when the flag is set, a treasury withdrawal otherwise), made
different from another of the same kind by the lovelace of its deposit.
-}
guardedProposal :: Bool -> Word8 -> ProposalProcedure ConwayEra
guardedProposal parameterChange seed =
    ProposalProcedure
        { pProcDeposit = Coin (1_000_000 + toInteger seed)
        , pProcReturnAddr =
            AccountAddress Testnet (AccountId (ScriptHashObj (scriptHashOf 0x01)))
        , pProcGovAction =
            if parameterChange
                then ParameterChange SNothing emptyPParamsUpdate guardrail
                else TreasuryWithdrawals Map.empty guardrail
        , pProcAnchor =
            Anchor
                ( fromMaybe
                    (error "Support.SignViewRedeemers: not a url")
                    (textToUrl 128 "https://example.test/proposal")
                )
                ( unsafeMakeSafeHash
                    ( fromMaybe
                        (error "Support.SignViewRedeemers: not a hash")
                        (hashFromBytes (BS.replicate 32 2))
                    )
                )
        }
  where
    guardrail = SJust (scriptHashOf seed)

-- * Redeemer data

-- | The data of a redeemer of the blueprint's shape, every field the seed's.
matching :: Integer -> PLC.Data
matching seed =
    PLC.Constr
        0
        [ PLC.I seed
        , PLC.I (seed * 100)
        , PLC.B (BS.pack [fromIntegral seed, 0xff])
        ]

-- | Data the blueprint does not decode: one field where it has three.
mismatching :: Integer -> PLC.Data
mismatching seed = PLC.Constr 0 [PLC.I seed]

{- | The typed spelling of 'matching' under the titles of the blueprint, in
the order the blueprint declares them: by name, as a typed datum is.
-}
typedAction :: [String] -> Integer -> String
typedAction titles seed =
    "Constr 0 {"
        <> intercalate
            ", "
            [ name <> ": " <> value
            | (name, value) <- sortOn fst (zip titles values)
            ]
        <> "}"
  where
    values =
        [ show seed
        , show (seed * 100)
        , "0x" <> hexOf (BS.pack [fromIntegral seed, 0xff])
        ]

{- | A blueprint written in the directory for the redeemers of one role: one
constructor of three fields whose titles carry the role, so that the
names of a redeemer say which blueprint decoded it. The titles are not
in alphabetical order, the order the view must not depend on.
-}
roleBlueprint :: FilePath -> String -> IO FilePath
roleBlueprint dir role = do
    let file = dir </> ("redeemer-" <> role <> ".cip57.json")
        field :: String -> String -> Value
        field title kind = object ["title" .= title, "dataType" .= kind]
    encodeFile file $
        object
            [ "preamble"
                .= object ["title" .= role, "plutusVersion" .= ("v3" :: String)]
            , "validators"
                .= [ object
                        [ "title" .= (role <> ".action")
                        , "redeemer"
                            .= object
                                [ "title" .= ("action" :: String)
                                , "schema"
                                    .= object ["$ref" .= ("#/definitions/Action" :: String)]
                                ]
                        ]
                   ]
            , "definitions"
                .= object
                    [ "Action"
                        .= object
                            [ "title" .= ("Action" :: String)
                            , "dataType" .= ("constructor" :: String)
                            , "index" .= (0 :: Int)
                            , "fields"
                                .= [ field (role <> "_payee") "integer"
                                   , field (role <> "_bond") "integer"
                                   , field (role <> "_memo") "bytes"
                                   ]
                            ]
                    ]
            ]
    pure file

-- | The blueprint of one field whose title is hostile, under the fixtures.
hostileRedeemerBlueprint :: FilePath
hostileRedeemerBlueprint =
    "packages/blueprints/blueprints/hostile-redeemer.cip57.json"

{- | The titles of the fields of a definition of a blueprint file, in the
order the blueprint declares them: read from the file the package carries.
-}
fieldTitles :: FilePath -> String -> IO [String]
fieldTitles file definition = do
    parsed <- eitherDecodeFileStrict (fixtures </> file)
    case parsed of
        Right (Object top)
            | Just (Object defs) <- KeyMap.lookup "definitions" top
            , Just (Object def) <- KeyMap.lookup (Key.fromString definition) defs
            , Just (Array fields) <- KeyMap.lookup "fields" def ->
                pure
                    [ T.unpack title
                    | Object field <- toList fields
                    , Just (String title) <- [KeyMap.lookup "title" field]
                    ]
        other ->
            fail
                ( "not a blueprint with "
                    <> definition
                    <> ": "
                    <> take 80 (show other)
                )

-- | The execution units of the n-th redeemer: memory, steps.
units :: Word64 -> (Word64, Word64)
units n = (1000 + n, 2000 + n)

-- * Rule set packages

{- | A rule set package written in the directory, loaded by the loader of
the library: its overlay declares the entities (no overlay when there are
none) and its blueprints are registered at the scripts given, each a
script hash in hex and a blueprint file named under the fixtures.
-}
packageWith
    :: FilePath
    -> [Declared]
    -> [(String, FilePath)]
    -> IO RuleSetPackage
packageWith dir entities blueprints = do
    let overlay = dir </> "names.ttl"
    BS.writeFile overlay (TE.encodeUtf8 (namingRules entities))
    path <-
        writeRuleSet
            (dir </> "set")
            noRules
                { specEvidence =
                    ["resolved-inputs"] <> ["overlay" | not (null entities)]
                , specOverlay = if null entities then Nothing else Just overlay
                , specBlueprints = blueprints
                }
    loaded path

-- * Spelling

-- | A voter as the view spells it, from the bytes of its credential.
voterText :: Voter -> String
voterText = \case
    CommitteeVoter (KeyHashObj (KeyHash h)) ->
        "committee hot key " <> hexOf (hashToBytes h)
    CommitteeVoter (ScriptHashObj (ScriptHash h)) ->
        "committee hot script " <> hexOf (hashToBytes h)
    DRepVoter (KeyHashObj (KeyHash h)) ->
        "DRep key " <> hexOf (hashToBytes h)
    DRepVoter (ScriptHashObj (ScriptHash h)) ->
        "DRep script " <> hexOf (hashToBytes h)
    StakePoolVoter (KeyHash h) ->
        "stake pool " <> hexOf (hashToBytes h)

-- | The line that says a redeemer does not match the blueprint of its script.
mismatchLine :: String
mismatchLine = "    redeemer does not match the blueprint of its script"

-- * The recorded checkpoint advance

{- | The rule set package of the checkpoint register of cardano-keri, as
the fixtures hold it (@test/fixtures/rules/PROVENANCE.md@).
-}
keriPackage :: FilePath
keriPackage = fixtures </> "packages" </> "register-advance"

-- | A transaction recorded as hex in the package, decoded by the ledger.
recorded :: FilePath -> IO ConwayTx
recorded file = do
    hex' <- BS.readFile (keriPackage </> file)
    bytes <- either fail pure (B16.decode (BS.filter (> 32) hex'))
    either
        (fail . show)
        pure
        ( decodeFullAnnotator
            (eraProtVerHigh @ConwayEra)
            "transaction"
            decCBOR
            (BL.fromStrict bytes)
        )

{- | The lines of the one transaction of the view of a transaction that
spends the register output the package records, under the package.
-}
advanceBlock :: ConwayTx -> IO [String]
advanceBlock tx = do
    producerTx <- recorded "producers/register-output.hex"
    package <- loaded keriPackage
    case blocksOf
        ( bundleView
            (Just package)
            (v2Bundle [resolvable producerTx tx] [producerTx])
        ) of
        block : _ -> pure block
        [] -> fail "no transaction in the view"

{- | The advance as a bundle can resolve it. The recorded transaction also
spends an output of a wallet that no producer holds, which a bundle
refuses; that input is dropped, and the redeemer, which points at the
output of the register, follows it to its new place.
-}
resolvable :: ConwayTx -> ConwayTx -> ConwayTx
resolvable producerTx tx =
    tx
        & bodyTxL . inputsTxBodyL .~ kept
        & withRedeemers [(Spend 0, datum, execution)]
  where
    kept =
        Set.filter
            (\(TxIn txid _) -> txid == txIdTx producerTx)
            (tx ^. bodyTxL . inputsTxBodyL)
    (_, datum, execution) = advanceRedeemer tx

{- | The one spend redeemer a recorded advance carries: the index of its
input, its data and its execution units.
-}
advanceRedeemer :: ConwayTx -> (Int, PLC.Data, (Word64, Word64))
advanceRedeemer tx = case Map.toAscList (unRedeemers (tx ^. witsTxL . rdmrsTxWitsL)) of
    [(ConwaySpending (AsIx i), (datum, ExUnits mem steps))] ->
        ( fromIntegral i
        , getPlutusData datum
        , (fromIntegral mem, fromIntegral steps)
        )
    other -> error ("not one spend redeemer: " <> show (length other))

{- | The advance with a field more in its redeemer than the blueprint of
its script declares, so the blueprint does not decode it.
-}
mismatchedAdvance :: ConwayTx -> ConwayTx
mismatchedAdvance tx =
    tx
        & withRedeemers
            [
                ( Spend (fromIntegral i)
                , PLC.Constr 0 [PLC.I 1, PLC.Constr 0 [], PLC.I 0, PLC.I 99]
                , units 5
                )
            ]
  where
    (i, _, _) = advanceRedeemer tx
