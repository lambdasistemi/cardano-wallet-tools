{-# LANGUAGE DataKinds #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-deprecations #-}

{- |
Module      : Support.SignView
Description : Producers and oracles for the signer's view specs
License     : Apache-2.0

Everything the view specs compare against is obtained from a producer:
transactions are built with the ledger, hashes are computed over the
bytes by the hashing primitive and not by the code under test, the
treasury bundle and its rule set package are recorded data
(@test/fixtures/signer-view/PROVENANCE.md@), and the rule sets that name
addresses are written here, one entity to a line, so a spec can say which
identifier of which kind declares which label.
-}
module Support.SignView
    ( -- * The treasury bundle
      treasuryBundleFile
    , treasuryRulesDirectory
    , treasuryGoldenFile
    , treasuryMagic
    , signViewRun
    , signViewRunWith
    , treasuryRun
    , treasuryBundleWith
    , treasuryTransaction

      -- * The view as a function
    , viewOf
    , plainView
    , bundleView
    , blocksOf

      -- * Transactions
    , plainTx
    , withMetadata
    , withMetadataBytes
    , carriedAuxBytes
    , withCarriedAux
    , withoutAux
    , withoutAuxHash
    , withRequiredSigners
    , withValidity
    , withInputs
    , withCollateralInputs
    , withReferenceInputs
    , withTotalCollateral
    , withCollateralReturn
    , withDonation
    , withFee
    , withMint
    , withWithdrawal
    , withRedeemers
    , Purpose (..)
    , rewardAccountText

      -- * Producers and bundles
    , producerOf
    , v2Bundle
    , v1Bundle
    , bundleWithEffects

      -- * Rule sets that name credentials
    , Declared (..)
    , Kind (..)
    , namingRules
    , namingPackage

      -- * Text
    , independentVisible
    , addressLabelled

      -- * Oracles over the ledger's own decoding
    , bodyAuxHash
    , carriedAuxHash
    , sectionOf
    , refOf
    , renderData
    , must
    , only
    , keyOutputOf
    ) where

import Cardano.Crypto.DSIGN (Ed25519DSIGN, SignKeyDSIGN)
import Cardano.Crypto.Hash (hashFromBytes, hashToBytes, hashWith)
import Cardano.Crypto.Hash.Blake2b (Blake2b_256)
import Cardano.Ledger.Address
    ( AccountAddress
    , Withdrawals (..)
    , serialiseRewardAccount
    , pattern RewardAccount
    )
import Cardano.Ledger.Api.Scripts.Data (Data (..))
import Cardano.Ledger.Api.Tx (auxDataTxL, bodyTxL, witsTxL)
import Cardano.Ledger.Api.Tx.AuxData
    ( Metadatum
    , metadataTxAuxDataL
    , mkBasicTxAuxData
    )
import Cardano.Ledger.Api.Tx.Body
    ( ValidityInterval (..)
    , auxDataHashTxBodyL
    , collateralInputsTxBodyL
    , collateralReturnTxBodyL
    , feeTxBodyL
    , inputsTxBodyL
    , mintTxBodyL
    , referenceInputsTxBodyL
    , reqSignerHashesTxBodyL
    , totalCollateralTxBodyL
    , treasuryDonationTxBodyL
    , vldtTxBodyL
    , withdrawalsTxBodyL
    )
import Cardano.Ledger.Api.Tx.Out (TxOut, mkBasicTxOut)
import Cardano.Ledger.Api.Tx.Wits
    ( AsIx (..)
    , Redeemers (..)
    , rdmrsTxWitsL
    )
import Cardano.Ledger.BaseTypes
    ( Network (Testnet)
    , SlotNo (..)
    , StrictMaybe (..)
    )
import Cardano.Ledger.Binary
    ( decCBOR
    , decodeFullAnnotator
    , serialize'
    )
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Conway.Scripts (ConwayPlutusPurpose (..))
import Cardano.Ledger.Core
    ( TxAuxData
    , eraProtVerHigh
    , extractHash
    , hashTxAuxData
    )
import Cardano.Ledger.Credential (Credential (..))
import Cardano.Ledger.Hashes (ScriptHash (..), unTxAuxDataHash)
import Cardano.Ledger.Keys (KeyHash (..))
import Cardano.Ledger.Mary.Value
    ( AssetName (..)
    , MaryValue (..)
    , MultiAsset (..)
    , PolicyID (..)
    )
import Cardano.Ledger.Plutus.ExUnits (ExUnits (..))
import Cardano.Ledger.TxIn (TxIn (..))
import Cardano.Tx.RuleSet (RuleSetPackage)
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , BundleTransaction (..)
    , decodeBundle
    )
import Cardano.Wallet.Tools.Ledger.Envelope
    ( TextEnvelope (..)
    , decodeTransactionEnvelope
    )
import Cardano.Wallet.Tools.Ledger.Rules (PinStatus (..))
import Cardano.Wallet.Tools.Ledger.SignBundle (signerView)
import Codec.Binary.Bech32 qualified as Bech32
import Data.Aeson (Value (..), eitherDecodeStrict, encode)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Lazy qualified as BSL
import Data.Char
    ( GeneralCategory (Format)
    , generalCategory
    , isControl
    )
import Data.List (intercalate, isPrefixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word32, Word64)
import Lens.Micro ((&), (.~), (^.))
import PlutusCore.Data qualified as PLC
import Support.Ledger
import Support.Offline (cwtWith, writeVaultOf)
import Support.Resolution
    ( bundleJson
    , honestEntry
    , produces
    , refText
    )
import Support.Rules
    ( RuleSpec (..)
    , loaded
    , noRules
    , writeRuleSet
    )
import Support.Vault (withTempDir)
import Support.Wallet (Run)
import System.FilePath ((</>))

-- * The treasury bundle

-- | The recorded bundle of the treasury transaction, version 2.
treasuryBundleFile :: FilePath
treasuryBundleFile =
    "test" </> "fixtures" </> "signer-view" </> "treasury-bundle.json"

-- | The rule set package of the treasury, the directory @--rules@ names.
treasuryRulesDirectory :: FilePath
treasuryRulesDirectory =
    "test" </> "fixtures" </> "signer-view" </> "internal-movement"

{- | What @cwt sign@ wrote on standard error for the treasury bundle and
package, up to the refusal on the passphrase.
-}
treasuryGoldenFile :: FilePath
treasuryGoldenFile =
    "test" </> "fixtures" </> "signer-view" </> "treasury-view.golden.txt"

-- | The network magic of the treasury's chain.
treasuryMagic :: String
treasuryMagic = "764824073"

{- | @cwt sign@ on a bundle file, with a vault of a test key and a
passphrase descriptor that is not open: the view is written, then the
process refuses on the passphrase with status 25. Nothing is signed and no
real key is read.
-}
signViewRun :: Maybe FilePath -> String -> FilePath -> IO Run
signViewRun = signViewRunWith []

{- | The same with variables added to the environment of the process, such
as a locale.
-}
signViewRunWith
    :: [(String, String)] -> Maybe FilePath -> String -> FilePath -> IO Run
signViewRunWith added rules magic' bundle = withTempDir "view" $ \dir -> do
    let vault = dir </> "stage.age"
    writeVaultOf vault fixedKey
    cwtWith
        added
        "/dev/null"
        ( [ "sign"
          , bundle
          , "--signing-key-vault"
          , vault
          , "--network-magic"
          , magic'
          , "--passphrase-fd"
          , "900"
          ]
            <> maybe [] (\r -> ["--rules", r]) rules
        )

-- | The signer's view of the recorded treasury bundle and package.
treasuryRun :: IO Run
treasuryRun =
    signViewRun
        (Just treasuryRulesDirectory)
        treasuryMagic
        treasuryBundleFile

{- | The recorded treasury bundle with its one transaction's envelope
replaced by what the function makes of the transaction. The identity the
bundle records is left as it is: the body is not touched by the functions
the specs pass, so it is still the body's hash.
-}
treasuryBundleWith :: (ConwayTx -> ConwayTx) -> IO ByteString
treasuryBundleWith change = do
    raw <- BS.readFile treasuryBundleFile
    tx <- treasuryTransaction
    let new = envelopeOfTx (change tx)
    case eitherDecodeStrict raw of
        Right (Object top)
            | Just (Array entries) <- KeyMap.lookup "transactions" top
            , [Object entry] <- foldr (:) [] entries ->
                pure . BSL.toStrict . encode . Object $
                    KeyMap.insert
                        "transactions"
                        ( Array
                            ( pure
                                ( Object
                                    ( KeyMap.insert
                                        "envelope"
                                        ( Object
                                            ( KeyMap.fromList
                                                [ (Key.fromText "type", String (envelopeType new))
                                                , (Key.fromText "description", String (envelopeDescription new))
                                                , (Key.fromText "cborHex", String (envelopeCborHex new))
                                                ]
                                            )
                                        )
                                        entry
                                    )
                                )
                            )
                        )
                        top
        other -> fail ("not the treasury bundle: " <> take 80 (show other))

-- | The transaction of the recorded treasury bundle, decoded by the ledger.
treasuryTransaction :: IO ConwayTx
treasuryTransaction = do
    raw <- BS.readFile treasuryBundleFile
    case decodeBundle raw of
        Right bundle -> case bundleTransactions bundle of
            tx :| _ ->
                either
                    (fail . ("the treasury transaction: " <>))
                    pure
                    (decodeTransactionEnvelope (bundleTxEnvelope tx))
        Left refusal -> fail ("the treasury bundle: " <> show refusal)

-- * The view as a function

-- | The view of a bundle, as lines.
bundleView :: Maybe RuleSetPackage -> Bundle -> [String]
bundleView rules =
    map T.unpack
        . signerView
            ((,) IdentityNotPinned <$> rules)
            "context: none in use"
            Nothing

-- | The view of the transactions of a version 1 bundle.
viewOf :: [ConwayTx] -> [String]
viewOf = bundleView Nothing . v1Bundle

-- | The view of one transaction in a version 1 bundle, with no rules.
plainView :: ConwayTx -> [String]
plainView tx = viewOf [tx]

{- | The lines of a view cut into one block per transaction: a block starts
at its header line and takes the indented lines that follow.
-}
blocksOf :: [String] -> [[String]]
blocksOf ls = case dropWhile (not . isPrefixOf "transaction ") ls of
    [] -> []
    header : rest ->
        let (body, more) = break (isPrefixOf "transaction ") rest
        in  (header : takeWhile (isPrefixOf "  ") body) : blocksOf more

-- * Transactions

-- | A transaction with one input and one output and nothing else.
plainTx :: ConwayTx
plainTx = txOf (spendingBody fixedKey [funding 1] 5000)

{- | The transaction carrying the metadata, with the body committing to
the hash of it.
-}
withMetadata :: [(Word64, Metadatum)] -> ConwayTx -> ConwayTx
withMetadata entries tx =
    tx
        & bodyTxL . auxDataHashTxBodyL .~ SJust (hashTxAuxData aux)
        & auxDataTxL .~ SJust aux
  where
    aux :: TxAuxData ConwayEra
    aux = mkBasicTxAuxData & metadataTxAuxDataL .~ Map.fromList entries

{- | The transaction carrying the auxiliary data that the bytes decode to,
with the body committing to the hash the ledger gives that data.
-}
withMetadataBytes :: ByteString -> ConwayTx -> ConwayTx
withMetadataBytes bytes tx =
    tx
        & bodyTxL . auxDataHashTxBodyL .~ SJust (hashTxAuxData aux)
        & auxDataTxL .~ SJust aux
  where
    aux = carriedAux bytes

{- | Auxiliary data as the bytes carry it: the same metadata an encoder
would write as @a1 01 63 61 62 63@, written as an indefinite-length map,
which the ledger decodes and keeps the original bytes of.
-}
carriedAuxBytes :: ByteString
carriedAuxBytes = BS.pack [0xbf, 0x01, 0x63, 0x61, 0x62, 0x63, 0xff]

-- | Auxiliary data the ledger decodes from bytes.
carriedAux :: ByteString -> TxAuxData ConwayEra
carriedAux bytes =
    either
        (error . ("Support.SignView: auxiliary data: " <>) . show)
        id
        ( decodeFullAnnotator
            (eraProtVerHigh @ConwayEra)
            "auxiliary data"
            decCBOR
            (BSL.fromStrict bytes)
        )

-- | The transaction carrying other auxiliary data, the body untouched.
withCarriedAux :: [(Word64, Metadatum)] -> ConwayTx -> ConwayTx
withCarriedAux entries tx = tx & auxDataTxL .~ SJust aux
  where
    aux :: TxAuxData ConwayEra
    aux = mkBasicTxAuxData & metadataTxAuxDataL .~ Map.fromList entries

-- | The transaction with no auxiliary data carried, the body untouched.
withoutAux :: ConwayTx -> ConwayTx
withoutAux tx = tx & auxDataTxL .~ SNothing

-- | The transaction whose body commits to no auxiliary data, the data kept.
withoutAuxHash :: ConwayTx -> ConwayTx
withoutAuxHash tx = tx & bodyTxL . auxDataHashTxBodyL .~ SNothing

-- | The transaction requiring the key hashes given.
withRequiredSigners :: [ByteString] -> ConwayTx -> ConwayTx
withRequiredSigners hashes tx =
    tx
        & bodyTxL . reqSignerHashesTxBodyL
            .~ Set.fromList
                [ KeyHash
                    ( fromMaybe
                        (error "Support.SignView: not a key hash")
                        (hashFromBytes hash)
                    )
                | hash <- hashes
                ]

-- | The transaction valid from and until the slots given.
withValidity :: Maybe Word64 -> Maybe Word64 -> ConwayTx -> ConwayTx
withValidity from until' tx =
    tx
        & bodyTxL . vldtTxBodyL
            .~ ValidityInterval
                (maybe SNothing (SJust . SlotNo) from)
                (maybe SNothing (SJust . SlotNo) until')

-- | The transaction spending exactly the references given.
withInputs :: [TxIn] -> ConwayTx -> ConwayTx
withInputs refs tx = tx & bodyTxL . inputsTxBodyL .~ Set.fromList refs

-- | The transaction with the collateral inputs given.
withCollateralInputs :: [TxIn] -> ConwayTx -> ConwayTx
withCollateralInputs refs tx =
    tx & bodyTxL . collateralInputsTxBodyL .~ Set.fromList refs

-- | The transaction donating the lovelace given to the treasury (body field 22).
withDonation :: Integer -> ConwayTx -> ConwayTx
withDonation lovelace tx =
    tx & bodyTxL . treasuryDonationTxBodyL .~ Coin lovelace

-- | The transaction paying the fee given.
withFee :: Integer -> ConwayTx -> ConwayTx
withFee lovelace tx = tx & bodyTxL . feeTxBodyL .~ Coin lovelace

-- | The transaction with the reference inputs given.
withReferenceInputs :: [TxIn] -> ConwayTx -> ConwayTx
withReferenceInputs refs tx =
    tx & bodyTxL . referenceInputsTxBodyL .~ Set.fromList refs

-- | The transaction with a total collateral.
withTotalCollateral :: Integer -> ConwayTx -> ConwayTx
withTotalCollateral lovelace tx =
    tx & bodyTxL . totalCollateralTxBodyL .~ SJust (Coin lovelace)

-- | The transaction with a collateral return.
withCollateralReturn :: TxOut ConwayEra -> ConwayTx -> ConwayTx
withCollateralReturn out tx =
    tx & bodyTxL . collateralReturnTxBodyL .~ SJust out

-- | The transaction minting one asset of a policy.
withMint :: ByteString -> ConwayTx -> ConwayTx
withMint policy tx =
    tx
        & bodyTxL . mintTxBodyL
            .~ MultiAsset
                ( Map.singleton
                    ( PolicyID
                        ( ScriptHash
                            ( fromMaybe
                                (error "Support.SignView: not a policy")
                                (hashFromBytes policy)
                            )
                        )
                    )
                    (Map.singleton (AssetName mempty) 1)
                )

-- | The transaction withdrawing from the reward account of a key hash.
withWithdrawal :: ByteString -> ConwayTx -> ConwayTx
withWithdrawal hash tx =
    tx
        & bodyTxL . withdrawalsTxBodyL
            .~ Withdrawals (Map.singleton (rewardAccountOf hash) (Coin 7))

rewardAccountOf :: ByteString -> AccountAddress
rewardAccountOf hash =
    RewardAccount
        Testnet
        ( KeyHashObj
            ( KeyHash
                ( fromMaybe
                    (error "Support.SignView: not a key hash")
                    (hashFromBytes hash)
                )
            )
        )

{- | The reward account of a key hash as bech32, built from its serialised
bytes by the bech32 library and not by the code under test.
-}
rewardAccountText :: ByteString -> Text
rewardAccountText hash =
    either (error . show) id $
        Bech32.encode
            ( either
                (error . show)
                id
                (Bech32.humanReadablePartFromText "stake_test")
            )
            ( Bech32.dataPartFromBytes
                (serialiseRewardAccount (rewardAccountOf hash))
            )

-- | What a redeemer is for, by the position the ledger gives it.
data Purpose
    = Spend Word32
    | Mint Word32
    | Certify Word32
    | Reward Word32
    | Vote Word32
    | Propose Word32
    deriving stock (Eq, Show)

{- | The transaction carrying redeemers: for each, the purpose and index,
the plutus data and the execution units (memory, steps).
-}
withRedeemers
    :: [(Purpose, PLC.Data, (Word64, Word64))] -> ConwayTx -> ConwayTx
withRedeemers entries tx =
    tx
        & witsTxL . rdmrsTxWitsL
            .~ Redeemers
                ( Map.fromList
                    [ ( purposeOf purpose
                      , (Data datum, ExUnits (fromIntegral mem) (fromIntegral steps))
                      )
                    | (purpose, datum, (mem, steps)) <- entries
                    ]
                )
  where
    purposeOf = \case
        Spend i -> ConwaySpending (AsIx i)
        Mint i -> ConwayMinting (AsIx i)
        Certify i -> ConwayCertifying (AsIx i)
        Reward i -> ConwayRewarding (AsIx i)
        Vote i -> ConwayVoting (AsIx i)
        Propose i -> ConwayProposing (AsIx i)

-- * Producers and bundles

{- | A producing transaction of a number and the outputs it pays: its
outputs are what a target of the bundle references.
-}
producerOf :: Int -> [TxOut ConwayEra] -> ConwayTx
producerOf = produces

-- | A version 2 bundle of the targets with the producers given.
v2Bundle :: [ConwayTx] -> [ConwayTx] -> Bundle
v2Bundle targets producers =
    case decodeBundle
        ( BSL.toStrict
            (encode (bundleJson targets (map honestEntry producers)))
        ) of
        Right bundle -> bundle
        Left refusal -> error ("Support.SignView: " <> show refusal)

-- | A version 1 bundle: no producers, so nothing resolves.
v1Bundle :: [ConwayTx] -> Bundle
v1Bundle = bundleOf

{- | A version 1 bundle whose transactions carry the effects given: the
writer's claims, which the view never shows.
-}
bundleWithEffects :: [Text] -> [ConwayTx] -> Bundle
bundleWithEffects effects txs =
    let bundle = bundleOf txs
    in  bundle
            { bundleTransactions =
                fmap
                    (\t -> t{bundleTxEffects = effects})
                    (bundleTransactions bundle)
            }

-- * Rule sets that name credentials

-- | The kind of an identifier an overlay declares.
data Kind
    = PaymentKey
    | PaymentScript
    | StakeKey
    | StakeScript
    | PoolId
    | DRepKey
    | DRepScript
    | CommitteeColdKey
    | CommitteeColdScript
    | CommitteeHotKey
    | CommitteeHotScript
    | Policy
    deriving stock (Eq, Show)

-- | An entity of an overlay: its label, and the kind and bytes it declares.
data Declared = Declared
    { declaredLabel :: Text
    , declaredKind :: Kind
    , declaredBytes :: ByteString
    , declaredNode :: Maybe Text
    -- ^ the label of the blank identifier node; a generated
    -- label when there is none
    }

{- | The turtle of an overlay of entities, each with one identifier node,
a blank node, as the treasury overlay writes them.
-}
namingRules :: [Declared] -> Text
namingRules entities =
    T.unlines $
        [ "@prefix cardano: <https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#> ."
        , "@prefix rdfs:    <http://www.w3.org/2000/01/rdf-schema#> ."
        , "@prefix at:      <https://example.test/names#> ."
        , ""
        ]
            <> concat
                [ [ "at:entity" <> T.pack (show i) <> " a cardano:Entity ;"
                  , "    rdfs:label \"" <> declaredLabel e <> "\" ;"
                  , "    cardano:hasIdentifier " <> nodeOf i e <> " ."
                  , ""
                  , nodeOf i e <> " a cardano:Identifier ;"
                  , "    cardano:leafType \"" <> T.pack (show (declaredKind e)) <> "\" ;"
                  , "    cardano:bytesHex \""
                        <> TE.decodeUtf8 (B16.encode (declaredBytes e))
                        <> "\" ."
                  , ""
                  ]
                | (i, e) <- zip [0 :: Int ..] entities
                ]

-- | The identifier node of the n-th entity: a blank node, or the IRI named.
nodeOf :: Int -> Declared -> Text
nodeOf i e = case declaredNode e of
    Just name -> "_:" <> name
    Nothing -> "_:identifier" <> T.pack (show i)

{- | A rule set package in the directory whose overlay declares the
entities given, loaded by the loader of the library.
-}
namingPackage :: FilePath -> [Declared] -> IO RuleSetPackage
namingPackage dir entities = do
    let overlay = dir </> "names.ttl"
    BS.writeFile overlay (TE.encodeUtf8 (namingRules entities))
    package <-
        writeRuleSet
            (dir </> "set")
            noRules
                { specEvidence = ["resolved-inputs", "overlay"]
                , specOverlay = Just overlay
                }
    loaded package

-- * Text

{- | A line with every control and format character replaced by a space,
written here and not taken from the code under test.
-}
independentVisible :: Text -> Text
independentVisible = T.map $ \c ->
    if c /= '\t' && (isControl c || generalCategory c == Format)
        then ' '
        else c

{- | A row that names an address with a label, as the view writes it: the
address, a space, the label in parentheses.
-}
addressLabelled :: String -> String -> String
addressLabelled address label = address <> " (" <> label <> ")"

-- * Oracles over the ledger's own decoding

-- | The hash of auxiliary data the body commits to, as the ledger holds it.
bodyAuxHash :: ConwayTx -> Maybe ByteString
bodyAuxHash tx = case tx ^. bodyTxL . auxDataHashTxBodyL of
    SJust h -> Just (hashToBytes (extractHash (unTxAuxDataHash h)))
    SNothing -> Nothing

{- | The hash of the auxiliary data a transaction carries: the blake2b-256
of the bytes the ledger serialises it as, which are the bytes it was
decoded from, computed by the hashing primitive.
-}
carriedAuxHash :: ConwayTx -> Maybe ByteString
carriedAuxHash tx = case tx ^. auxDataTxL of
    SJust aux ->
        Just
            ( hashToBytes
                ( hashWith @Blake2b_256
                    id
                    (serialize' (eraProtVerHigh @ConwayEra) aux)
                )
            )
    SNothing -> Nothing

{- | How the view spells Plutus data, written independently of the view:
a constructor with its tag and its fields in brackets, a list in
brackets, a map in braces as @key: value@ pairs, integers in decimal and
byte strings as @0x@ and hex. An empty list and an empty map are shown.
-}
renderData :: PLC.Data -> String
renderData = \case
    PLC.Constr tag fields ->
        "Constr " <> show tag <> " " <> bracketed (map renderData fields)
    PLC.List items -> bracketed (map renderData items)
    PLC.Map entries ->
        "{"
            <> intercalate
                ", "
                [renderData k <> ": " <> renderData v | (k, v) <- entries]
            <> "}"
    PLC.I n -> show n
    PLC.B bytes -> "0x" <> T.unpack (TE.decodeUtf8 (B16.encode bytes))
  where
    bracketed items = "[" <> intercalate ", " items <> "]"

-- | The lines of a section of a block: its header and what is indented under it.
sectionOf :: String -> [String] -> [String]
sectionOf name block = case dropWhile (not . isPrefixOf header) block of
    [] -> []
    h : rest -> h : takeWhile (isPrefixOf "    ") rest
  where
    header = "  " <> name <> ":"

-- | The value of a producer that must have one.
must :: String -> Maybe a -> a
must what = fromMaybe (error ("Support.SignView: no " <> what))

-- | The one line of a section that must be one line.
only :: [String] -> String
only = \case
    [line] -> line
    other -> error ("Support.SignView: expected one line, got " <> show other)

-- | A reference as @txid#index@, as the view spells it.
refOf :: TxIn -> String
refOf = refText

-- | An output of the given lovelace paid to the address of a key.
keyOutputOf :: SignKeyDSIGN Ed25519DSIGN -> Integer -> TxOut ConwayEra
keyOutputOf key lovelace =
    mkBasicTxOut (addressOf key) (MaryValue (Coin lovelace) mempty)
