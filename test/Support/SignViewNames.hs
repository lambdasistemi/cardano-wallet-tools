{-# LANGUAGE DataKinds #-}
{-# LANGUAGE PatternSynonyms #-}

{- |
Module      : Support.SignViewNames
Description : Producers and oracles for the names on the signer's view
License     : Apache-2.0

What the specs of the names compare against is obtained from a producer:
addresses, hashes and reward accounts from the ledger and a bech32
encoder, labels from the files the specs write. 'bareIdentifiers' is the
oracle of nothing-bare: it reads the rows a person reads and finds every
address and hash on them that no name follows, and every tab. The rows
and places the requirement leaves out are named there, one by one.
'shownOccurrences' counts what is shown on each kind of row, for
comparison with what the ledger's decoding puts there.
-}
module Support.SignViewNames
    ( -- * Own keys files
      Own (..)
    , ownFile
    , ownTurtle

      -- * The view
    , viewWith
    , signedBy
    , rowsOf

      -- * Spelling
    , hex
    , spelled
    , baseAddress
    , scriptAddress

      -- * Nothing bare
    , personRows
    , bareIdentifiers
    , namedIdentifiers
    , shownOccurrences
    , withoutName

      -- * A transaction with every kind of row
    , Everything (..)
    , everything
    ) where

import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Address
    ( Addr (..)
    , Withdrawals (..)
    , serialiseAddr
    )
import Cardano.Ledger.Api.Tx (bodyTxL)
import Cardano.Ledger.Api.Tx.Body
    ( certsTxBodyL
    , collateralInputsTxBodyL
    , collateralReturnTxBodyL
    , inputsTxBodyL
    , outputsTxBodyL
    , referenceInputsTxBodyL
    , reqSignerHashesTxBodyL
    , votingProceduresTxBodyL
    , withdrawalsTxBodyL
    )
import Cardano.Ledger.Api.Tx.Cert
    ( pattern RegPoolTxCert
    , pattern RetirePoolTxCert
    )
import Cardano.Ledger.Api.Tx.Out (TxOut, addrTxOutL, mkBasicTxOut)
import Cardano.Ledger.BaseTypes
    ( EpochNo (..)
    , StrictMaybe (..)
    )
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Conway.Governance
    ( Voter (..)
    , VotingProcedures (..)
    )
import Cardano.Ledger.Conway.TxCert
    ( ConwayDelegCert (..)
    , ConwayGovCert (..)
    , ConwayTxCert (..)
    , Delegatee (..)
    )
import Cardano.Ledger.Core (TxCert)
import Cardano.Ledger.Credential
    ( Credential (..)
    , StakeReference (..)
    )
import Cardano.Ledger.DRep (DRep (..))
import Cardano.Ledger.Keys (KeyHash (..), KeyRole (..))
import Cardano.Ledger.Mary.Value (MaryValue (..))
import Cardano.Ledger.State (StakePoolParams (..))
import Cardano.Ledger.TxIn (TxIn)
import Cardano.Tx.RuleSet (RuleSetPackage)
import Cardano.Wallet.Tools.Ledger.Bundle (Bundle (..))
import Cardano.Wallet.Tools.Ledger.LocalOverlay
    ( LocalOverlay
    , loadLocalOverlay
    )
import Cardano.Wallet.Tools.Ledger.Rules (PinStatus (..))
import Cardano.Wallet.Tools.Ledger.SignBundle (signerView)
import Codec.Binary.Bech32 qualified as Bech32
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.Char
    ( isAlphaNum
    , isDigit
    , isHexDigit
    , isPunctuation
    , isSymbol
    )
import Data.Foldable (toList)
import Data.List
    ( isInfixOf
    , isPrefixOf
    , isSuffixOf
    , nub
    , stripPrefix
    )
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Lens.Micro ((&), (^.))
import PlutusCore.Data qualified as PLC
import Support.Ledger
import Support.Resolution
    ( References (..)
    , byronTxOut
    , outRef
    , scriptOutputAt
    , targetOf
    )
import Support.SignView
    ( Declared (..)
    , Kind (..)
    , Purpose (..)
    , keyOutputOf
    , producerOf
    , withCollateralReturn
    , withRedeemers
    , withRequiredSigners
    )
import Support.SignViewRedeemers (withMints, withVotes)
import Support.SignViewScripts
    ( Language (..)
    , accountBech32
    , accountOf
    , credentialBytes
    , keyCredential
    , outputWithScript
    , poolOf
    , poolRegistrationParams
    , scriptCredential
    , scriptOf
    , withCertificates
    , withWithdrawals
    , withWitnessScripts
    )
import System.FilePath ((</>))

-- * Own keys files

-- | An entity of an own keys file.
data Own
    = -- | a label on an identifier the file describes, as an overlay does
      Described Declared
    | -- | a label on the canonical IRI of a payment key, not described
      PointsAt Text ByteString

{- | The Turtle of an own keys file: entities under a prefix that is not
the package's, identifier nodes blank.
-}
ownTurtle :: [Own] -> Text
ownTurtle entities =
    T.unlines $
        [ "@prefix cardano: <https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#> ."
        , "@prefix rdfs:    <http://www.w3.org/2000/01/rdf-schema#> ."
        , "@prefix own:     <urn:signer:overlay#> ."
        , ""
        ]
            <> concat (zipWith entity [0 :: Int ..] entities)
  where
    entity i = \case
        Described d ->
            let node = "_:" <> fromMaybe ("own" <> showT i) (declaredNode d)
            in  [ "own:entity" <> showT i <> " a cardano:Entity ;"
                , "    rdfs:label \"" <> declaredLabel d <> "\" ;"
                , "    cardano:hasIdentifier " <> node <> " ."
                , ""
                , node <> " a cardano:Identifier ;"
                , "    cardano:leafType \""
                    <> T.pack (show (declaredKind d))
                    <> "\" ;"
                , "    cardano:bytesHex \""
                    <> T.pack (hex (declaredBytes d))
                    <> "\" ."
                , ""
                ]
        PointsAt label bytes ->
            [ "own:entity" <> showT i <> " a cardano:Entity ;"
            , "    rdfs:label \"" <> label <> "\" ;"
            , "    cardano:hasIdentifier <urn:cardano:id:PaymentKey:"
                <> T.pack (hex bytes)
                <> "> ."
            , ""
            ]
    showT = T.pack . show

-- | The own keys file of the entities, written and read as @sign@ reads it.
ownFile :: FilePath -> [Own] -> IO LocalOverlay
ownFile dir entities = do
    let path = dir </> "own.ttl"
        bytes = TE.encodeUtf8 (ownTurtle entities)
    either (fail . T.unpack) pure (loadLocalOverlay path bytes)

-- * The view

-- | The view of a bundle, under a package and an own keys file.
viewWith
    :: Maybe RuleSetPackage
    -> Maybe LocalOverlay
    -> Bundle
    -> [String]
viewWith rules local =
    map T.unpack
        . signerView
            ((,) IdentityNotPinned <$> rules)
            "context: none in use"
            local

-- | The bundle listing exactly the addresses given as signers.
signedBy :: [Text] -> Bundle -> Bundle
signedBy signers bundle =
    bundle{bundleSigners = NonEmpty.fromList signers}

-- | The rows a person reads that hold the piece.
rowsOf :: String -> [String] -> [String]
rowsOf piece = filter (piece `isInfixOf`) . personRows

-- * Spelling

-- | Bytes as lowercase hex.
hex :: ByteString -> String
hex = BC.unpack . B16.encode

{- | An address of a test network as a row spells it: the bytes the
ledger serialises it to, by the bech32 library, which a base address
needs without the length limit; a Byron one in hex.
-}
spelled :: Addr -> String
spelled address = case address of
    Addr{} ->
        T.unpack $
            Bech32.encodeLenient
                ( either
                    (error . show)
                    id
                    (Bech32.humanReadablePartFromText "addr_test")
                )
                (Bech32.dataPartFromBytes (serialiseAddr address))
    AddrBootstrap{} -> "byron:" <> hex (serialiseAddr address)

-- | The address with the payment part of one and the stake part given.
baseAddress :: Addr -> Credential Staking -> Addr
baseAddress address stake = case address of
    Addr network payment _ ->
        Addr network payment (StakeRefBase stake)
    other -> other

-- | The address of the script of the 28 bytes, with no stake part.
scriptAddress :: ByteString -> Addr
scriptAddress hash = scriptOutputAt hash 1 ^. addrTxOutL

-- * Nothing bare

{- | A machine row, by its form: the kind word of a flow row, indented
twice and followed directly by a tab.
-}
isMachineRow :: String -> Bool
isMachineRow line = case stripPrefix "  " line of
    Just row ->
        let (word, after) = break (== '\t') row
        in  not (null after)
                && word
                    `elem` [ "deposit"
                           , "fee"
                           , "input"
                           , "mint"
                           , "output"
                           , "refund"
                           , "withdrawal"
                           ]
    Nothing -> False

{- | The rows a person reads, each with its place in the view and the
section it is in. Left out, by name: the machine rows; the
@rule set:@ and @local overlay:@ lines, which carry digests and a path; the
metadata section, the datum rows and the data of a redeemer, which are the
transaction's own bytes; the witness scripts section and the reference
script rows, which name a program and not an owner; the line that says why
the asset flow cannot be shown, which is the text of an error.
-}
indexedPersonRows :: [String] -> [(Int, String, String)]
indexedPersonRows = go "" . zip [0 ..]
  where
    go _ [] = []
    go section ((i, line) : rest)
        | isMachineRow line = go section rest
        | any
            (`isPrefixOf` line)
            ["rule set: ", "local overlay: ", "  asset flow cannot be shown: "] =
            go section rest
        | "    " `isPrefixOf` line =
            if section `elem` ["metadata", "witness scripts"]
                || any
                    (`isPrefixOf` line)
                    ["    datum", "    reference script: "]
                then go section rest
                else inner section i line : go section rest
        | "  " `isPrefixOf` line =
            let name = kindOfHead (takeWhile (/= ':') (drop 2 line))
            in  if name `elem` ["metadata", "witness scripts"]
                    then go name rest
                    else (i, name, line) : go name rest
        | otherwise = (i, "", line) : go "" rest
    inner section i line
        | section == "redeemers" =
            ( i
            , "redeemers " <> concat (take 1 (words line))
            , beforeData line
            )
        | otherwise = (i, section, line)
    kindOfHead name
        | "output " `isPrefixOf` name = "output"
        | "input " `isPrefixOf` name = "Byron input"
        | not (null name) && all isDigit name = "bundle signer"
        | otherwise = name
    -- what a redeemer row says before the data it carries
    beforeData line = case splitAt 4 line of
        (indent, row) -> indent <> upTo row
    upTo = \case
        ':' : ' ' : _ -> ": "
        c : more -> c : upTo more
        [] -> []

-- | The rows a person reads.
personRows :: [String] -> [String]
personRows view = [line | (_, _, line) <- indexedPersonRows view]

{- | Every address, stake address, Byron address and 28-byte hash on a
line, with what follows it. A policy id is left out: the part of an asset
id before its dot, and the item of a mint redeemer.
-}
identifiersOn :: String -> [(String, String)]
identifiersOn = go ""
  where
    go _ [] = []
    go before line@(c : rest)
        | wordChar c =
            let (run, after) = span wordChar line
                word = reverse (dropWhile (== ':') (reverse run))
                following = drop (length word) run <> after
            in  [ (word, following)
                | identifier word
                , not (policy before following)
                ]
                    <> go (before <> run) after
        | otherwise = go (before <> [c]) rest
    wordChar c = isAlphaNum c || c == '_' || c == ':'
    identifier word =
        any
            (`isPrefixOf` word)
            ["addr1", "addr_test1", "stake1", "stake_test1"]
            || maybe False allHex (stripPrefix "byron:" word)
            || (length word == 56 && allHex word)
    allHex s = not (null s) && all isHexDigit s
    policy before following =
        "." `isPrefixOf` following || "mint " `isSuffixOf` before

{- | Whether a name in parentheses comes right after an identifier: each
name between the commas has at least one visible character, apart from
the own keys file's mark, which alone stands for an entry with no label.
-}
namedBy :: String -> Bool
namedBy following = case stripPrefix " (" following of
    Just rest ->
        let (inside, closed) = break (== ')') rest
        in  not (null closed)
                && all visibleName (T.splitOn ", " (T.pack inside))
                && not (other inside)
    Nothing -> False
  where
    visibleName name =
        name == "[mine]"
            || T.any visible (fromMaybe name (T.stripSuffix " [mine]" name))
    visible c =
        (isAlphaNum c || isPunctuation c || isSymbol c)
            && c `notElem` ("\x115F\x1160\x3164\xFFA0\x2800" :: String)
    -- the parentheses of the view that are not names
    other inside =
        inside `elem` ["fee payer", "read, not spent"]
            || "mem " `isPrefixOf` inside
            || case span isDigit inside of
                (_ : _, " addresses") -> True
                _ -> False

identifiersBy :: Bool -> [String] -> [String]
identifiersBy named view =
    [ word
    | line <- personRows view
    , (word, following) <- identifiersOn line
    , namedBy following == named
    ]

{- | The identifiers on the rows a person reads that no name follows, and
every row with a tab that is not a machine row, whole.
-}
bareIdentifiers :: [String] -> [String]
bareIdentifiers view =
    identifiersBy False view
        <> [ line
           | line <- view
           , '\t' `elem` line
           , not (isMachineRow line)
           ]

-- | The identifiers on the rows a person reads that a name follows.
namedIdentifiers :: [String] -> [String]
namedIdentifiers = identifiersBy True

{- | Every address and hash a name follows, once for each time it is
shown, with the kind of row that shows it.
-}
shownOccurrences :: [String] -> [(String, String)]
shownOccurrences view =
    [ (section, word)
    | (_, section, line) <- indexedPersonRows view
    , (word, following) <- identifiersOn line
    , namedBy following
    ]

{- | Every view made from this one by taking the name from after one
identifier of one row a person reads, with the section of that row.
-}
withoutName :: [String] -> [(String, [String])]
withoutName view =
    [ (section, before <> (stripped : drop 1 after))
    | (i, section, _) <- indexedPersonRows view
    , let (before, after) = splitAt i view
    , line <- take 1 after
    , stripped <- takings line
    ]
  where
    takings line =
        [ take (length line - length following) line
            <> drop 1 (dropWhile (/= ')') following)
        | (_, following) <- identifiersOn line
        , namedBy following
        ]

-- * A transaction with every kind of row

{- | A transaction with every kind of row, the transaction that made what
it references, and what the ledger says it is about.
-}
data Everything = Everything
    { target :: ConwayTx
    , producers :: [ConwayTx]
    , signerAddresses :: [Text]
    , occurrences :: [(String, String)]
    -- ^ every address and hash a row shows, with or without a rule set,
    --     with the kind of row, once for each time the ledger's decoding of the
    --     transaction puts it there
    , underRules :: [(String, String)]
    -- ^ the voters, which a redeemer row says only under a rule set
    , flowNamed :: [(String, String)]
    -- ^ the showings a rule set takes away: the owners 'declared' names,
    --     whose row of the net flow gives the name alone
    , declared :: [Declared]
    -- ^ names for some of them, as a package would give
    }

-- | The transaction the specs of nothing-bare look at.
everything :: Everything
everything =
    Everything
        { target = transaction
        , producers = [producer]
        , signerAddresses = map (T.pack . spelled) signers
        , occurrences =
            occurrencesOf
                (map (T.pack . spelled) signers)
                (producers' Map.!)
                transaction
        , underRules =
            [ ("redeemers voting", voterHash voter)
            | voter <- Map.keys (unVotingProcedures votings)
            ]
        , flowNamed =
            [ ("net flow by owner", spelled owner)
            | owner <-
                [addressOf strangerKey, scriptAddress (bytesOf 0x11)]
            ]
        , declared =
            [ Declared "carol" PaymentKey (keyHashBytes strangerKey) Nothing
            , Declared "vault" PaymentScript (bytesOf 0x11) Nothing
            , Declared
                "staker"
                StakeKey
                (credentialBytes (keyCredential 0x31 :: Credential Staking))
                Nothing
            ]
        }
  where
    bytesOf = BS.replicate 28
    signers =
        [scriptAddress (bytesOf 0x11), addressOf strangerKey, base]
    producers' =
        Map.fromList
            (zip refs (toList (producer ^. bodyTxL . outputsTxBodyL)))
    votings = transaction ^. bodyTxL . votingProceduresTxBodyL
    drepOf :: Credential DRepRole -> DRep
    drepOf = \case
        KeyHashObj hash -> DRepKeyHash hash
        ScriptHashObj hash -> DRepScriptHash hash
    accounts =
        [ accountOf (keyCredential 0x41)
        , accountOf (scriptCredential 0x42)
        ]
    required =
        [ keyHashBytes fixedKey
        , keyHashBytes strangerKey
        , keyHashBytes thirdKey
        ]
    base = baseAddress (addressOf fixedKey) (keyCredential 0x51)
    value lovelace = MaryValue (Coin lovelace) mempty
    paid =
        [ mkBasicTxOut base (value 5_000_000)
        , keyOutputOf strangerKey 6_000_000
        , scriptOutputAt (bytesOf 0x11) 7_000_000
        , byronTxOut 8_000_000
        , outputWithScript
            (addressOf thirdKey)
            3_000_000
            (scriptOf PlutusV2 0x21 40)
        ]
    returned = mkBasicTxOut base (value 3_000_000)
    consumed :: [TxOut ConwayEra]
    consumed =
        [ scriptOutputAt (bytesOf 0x11) 30_000_000
        , byronTxOut 4_000_000
        , mkBasicTxOut base (value 40_000_000)
        , keyOutputOf thirdKey 9_000_000
        , scriptOutputAt (bytesOf 0x12) 2_000_000
        ]
    producer = producerOf 1 consumed
    refs = map (outRef producer) [0 .. 4]
    certificates :: [TxCert ConwayEra]
    certificates =
        [ ConwayTxCertDeleg
            (ConwayRegCert (keyCredential 0x31) (SJust (Coin 2_000_000)))
        , ConwayTxCertDeleg
            (ConwayUnRegCert (scriptCredential 0x32) (SJust (Coin 2_000_000)))
        , ConwayTxCertDeleg
            (ConwayDelegCert (keyCredential 0x33) (DelegStake (poolOf 0x34)))
        , ConwayTxCertDeleg
            ( ConwayDelegCert
                (keyCredential 0x31)
                (DelegVote (drepOf (keyCredential 0x73)))
            )
        , ConwayTxCertDeleg
            ( ConwayRegDelegCert
                (keyCredential 0x33)
                ( DelegStakeVote
                    (poolOf 0x34)
                    (drepOf (scriptCredential 0x74))
                )
                (Coin 2_000_000)
            )
        , ConwayTxCertGov
            (ConwayRegDRep (keyCredential 0x73) (Coin 500_000_000) SNothing)
        , ConwayTxCertGov
            (ConwayUnRegDRep (scriptCredential 0x74) (Coin 500_000_000))
        , ConwayTxCertGov (ConwayUpdateDRep (keyCredential 0x73) SNothing)
        , ConwayTxCertGov
            ( ConwayAuthCommitteeHotKey
                (keyCredential 0x71)
                (scriptCredential 0x72)
            )
        , ConwayTxCertGov
            ( ConwayResignCommitteeColdKey
                (scriptCredential 0x72)
                SNothing
            )
        , RetirePoolTxCert (poolOf 0x35) (EpochNo 580)
        , RegPoolTxCert (poolRegistrationParams (poolOf 0x36))
        ]
    voters =
        [ DRepVoter (keyCredential 0x61)
        , CommitteeVoter (scriptCredential 0x62)
        ]
    transaction =
        targetOf
            (References (take 3 refs) (take 1 (drop 2 refs)) (drop 3 refs))
            paid
            & withCollateralReturn returned
            & withRequiredSigners required
            & withCertificates certificates
            & withWithdrawals (zip accounts [1_500_000, 2_500_000])
            & withMints [0x66]
            & withVotes voters
            & withWitnessScripts [scriptOf PlutusV1 0x24 30]
            & withRedeemers
                ( [(Spend i, PLC.I 1, (1, 1)) | i <- [0 .. 2]]
                    <> [(Mint 0, PLC.I 2, (1, 1))]
                    <> [(Reward i, PLC.I 3, (1, 1)) | i <- [0, 1]]
                    <> [ (Certify (fromIntegral i), PLC.I 4, (1, 1))
                       | i <- [0 .. length certificates - 1]
                       ]
                    <> [(Vote i, PLC.I 5, (1, 1)) | i <- [0, 1]]
                )

{- | Every address and hash the rows show for a transaction, read from its
decoded body: the signer addresses given, then, row kind by row kind,
what each row names. The function looks a reference up in the outputs of
the transactions that made them.
-}
occurrencesOf
    :: [Text]
    -> (TxIn -> TxOut ConwayEra)
    -> ConwayTx
    -> [(String, String)]
occurrencesOf signers made tx =
    on "bundle signer" (map T.unpack signers)
        -- one row for each address the transaction spends from or pays
        <> on
            "net flow by owner"
            ( nub (map address (spent <> paid))
                <> map account withdrawn
            )
        <> on "output" (map address paid)
        <> on "required signers" (map keyHex required)
        <> on "inputs" (map address spent)
        <> on "collateral inputs" (map address collateral)
        <> on
            "collateral return"
            [ address out
            | SJust out <- [body ^. collateralReturnTxBodyL]
            ]
        <> on "reference inputs" (map address referenced)
        <> on
            "Byron input"
            [ address out
            | out <- spent <> collateral <> referenced
            , isByron (out ^. addrTxOutL)
            ]
        <> on
            "certificates"
            (concatMap certificateHashes (body ^. certsTxBodyL))
        <> on "withdrawals" (map account withdrawn)
        <> on "redeemers reward" (map account withdrawn)
  where
    body = tx ^. bodyTxL
    on kind items = [(kind, item) | item <- items]
    resolved field = map made (Set.toList (body ^. field))
    spent = resolved inputsTxBodyL
    collateral = resolved collateralInputsTxBodyL
    referenced = resolved referenceInputsTxBodyL
    paid = toList (body ^. outputsTxBodyL)
    required = Set.toList (body ^. reqSignerHashesTxBodyL)
    withdrawn =
        Map.keys (unWithdrawals (body ^. withdrawalsTxBodyL))
    address out = spelled (out ^. addrTxOutL)
    account = T.unpack . accountBech32
    keyHex (KeyHash hash) = hex (hashToBytes hash)
    isByron = \case
        AddrBootstrap{} -> True
        Addr{} -> False

-- | The hashes a certificate names, in the order its row names them.
certificateHashes :: TxCert ConwayEra -> [String]
certificateHashes = \case
    RegPoolTxCert params -> [poolHex (sppId params)]
    RetirePoolTxCert pool _ -> [poolHex pool]
    ConwayTxCertDeleg cert -> case cert of
        ConwayRegCert who _ -> [credentialHex who]
        ConwayUnRegCert who _ -> [credentialHex who]
        ConwayDelegCert who to -> credentialHex who : delegatees to
        ConwayRegDelegCert who to _ -> credentialHex who : delegatees to
    ConwayTxCertGov cert -> case cert of
        ConwayRegDRep who _ _ -> [credentialHex who]
        ConwayUnRegDRep who _ -> [credentialHex who]
        ConwayUpdateDRep who _ -> [credentialHex who]
        ConwayAuthCommitteeHotKey cold hot ->
            [credentialHex cold, credentialHex hot]
        ConwayResignCommitteeColdKey cold _ -> [credentialHex cold]
    other -> error ("no hashes expected for " <> show other)
  where
    delegatees = \case
        DelegStake pool -> [poolHex pool]
        DelegVote drep -> drepHex drep
        DelegStakeVote pool drep -> poolHex pool : drepHex drep
    drepHex = \case
        DRepKeyHash hash -> [credentialHex (KeyHashObj hash)]
        DRepScriptHash hash -> [credentialHex (ScriptHashObj hash)]
        DRepAlwaysAbstain -> []
        DRepAlwaysNoConfidence -> []

credentialHex :: Credential kr -> String
credentialHex = hex . credentialBytes

poolHex :: KeyHash StakePool -> String
poolHex (KeyHash hash) = hex (hashToBytes hash)

voterHash :: Voter -> String
voterHash = \case
    DRepVoter who -> credentialHex who
    CommitteeVoter who -> credentialHex who
    StakePoolVoter pool -> poolHex pool
