{- |
Module      : Cardano.Wallet.Tools.Ledger.SignViewSpec
Description : What the signer's view says of a transaction beyond its payments
License     : Apache-2.0

The view is a function of the bundle and the rule set, so these specs call
it and read its lines. Every transaction is built with the ledger, every
hash is computed by the hashing primitive over the bytes a transaction
carries, every expected line is derived from a producer (the ledger's
decoding, the bech32 encoder, the chunking of a text) and never copied
from the output under test. Each guard has its control: the metadata that
was altered after the body was built, the credential of another kind, the
row with nothing to name it.
-}
module Cardano.Wallet.Tools.Ledger.SignViewSpec (spec) where

import Cardano.Crypto.Hash (hashToBytes, hashWith)
import Cardano.Crypto.Hash.Blake2b (Blake2b_256)
import Cardano.Ledger.Api.Tx.AuxData (Metadatum (..))
import Control.Monad (forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.Function ((&))
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, sortOn)
import Data.Maybe (listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
import PlutusCore.Data qualified as PLC
import Support.Ledger
import Support.Resolution
    ( References (..)
    , fundingN
    , keyOutput
    , outRef
    , scriptOutputAt
    , targetOf
    )
import Support.SignView
import Support.SignViewNames (scriptAddress, spelled)
import Support.Vault (withTempDir)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

spec :: Spec
spec = describe "the signer's view of a transaction" $ do
    metadataCommitted
    metadataChunks
    metadataSafe
    namedRows
    namedSigners
    unresolvedRows
    validity
    absence
    redeemers
    fromTheBody

-- | The first block of a view: the lines of the one transaction.
blockOf :: [String] -> [String]
blockOf ls = case blocksOf ls of
    b : _ -> b
    [] -> error "no transaction in the view"

hex :: ByteString -> String
hex = BC.unpack . B16.encode

-- * metadata-committed-by-body

metadataCommitted :: Spec
metadataCommitted = describe
    "metadata is the transaction's only when the body commits to it"
    $ do
        let genuine = [(674, S "the-genuine-one-4410")]
            forged = [(674, S "claimed-as-committed-9137")]
            committed = withMetadata genuine plainTx
        it
            "shows it, with the hash the body commits to, when the hash of what is carried equals it"
            $ do
                let block = blockOf (plainView committed)
                    h = must "body hash" (bodyAuxHash committed)
                carriedAuxHash committed `shouldBe` Just h
                block
                    `shouldContain` [ "  metadata: committed by the body (auxiliary data hash "
                                        <> hex h
                                        <> ")"
                                    ]
                block `shouldContain` ["    674: the-genuine-one-4410"]
        it
            "states a mismatch in one line naming both hashes, and shows nothing of what is carried, when the data was altered after the body was built"
            $ do
                let altered = withCarriedAux forged committed
                    bodyHash = must "body hash" (bodyAuxHash altered)
                    carriedHash = must "carried hash" (carriedAuxHash altered)
                    block = blockOf (plainView altered)
                    metadata = sectionOf "metadata" block
                bodyHash `shouldNotBe` carriedHash
                length metadata `shouldBe` 1
                only metadata `shouldSatisfy` isInfixOf (hex bodyHash)
                only metadata `shouldSatisfy` isInfixOf (hex carriedHash)
                only metadata
                    `shouldSatisfy` (not . isInfixOf "committed by the body")
                concat block
                    `shouldSatisfy` (not . isInfixOf "claimed-as-committed-9137")
                concat block `shouldSatisfy` (not . isInfixOf "the-genuine-one-4410")
        it
            "states, naming the hash, that the body commits to data nothing carries"
            $ do
                let bare = withoutAux committed
                    bodyHash = must "body hash" (bodyAuxHash bare)
                    block = blockOf (plainView bare)
                    metadata = sectionOf "metadata" block
                carriedAuxHash bare `shouldBe` Nothing
                length metadata `shouldBe` 1
                only metadata `shouldSatisfy` isInfixOf (hex bodyHash)
                only metadata
                    `shouldSatisfy` (not . isInfixOf "committed by the body")
                concat block `shouldSatisfy` (not . isInfixOf "the-genuine-one-4410")
        it
            "states, naming the hash of what is carried, that the body commits to none, and shows nothing of it"
            $ do
                let loose = withoutAuxHash committed
                    carriedHash = must "carried hash" (carriedAuxHash loose)
                    block = blockOf (plainView loose)
                    metadata = sectionOf "metadata" block
                bodyAuxHash loose `shouldBe` Nothing
                length metadata `shouldBe` 1
                only metadata `shouldSatisfy` isInfixOf (hex carriedHash)
                only metadata
                    `shouldSatisfy` (not . isInfixOf "committed by the body")
                concat block `shouldSatisfy` (not . isInfixOf "the-genuine-one-4410")
        it "hashes the data as carried, not as it would be encoded again" $ do
            let tx = withMetadataBytes carriedAuxBytes plainTx
                independent = hashToBytes (hashWith @Blake2b_256 id carriedAuxBytes)
                canonical = BS.pack [0xa1, 0x01, 0x63, 0x61, 0x62, 0x63]
                reencoded = hashToBytes (hashWith @Blake2b_256 id canonical)
                block = blockOf (plainView tx)
            -- the control: the two encodings of the same metadata hash apart
            independent `shouldNotBe` reencoded
            bodyAuxHash tx `shouldBe` Just independent
            block
                `shouldContain` [ "  metadata: committed by the body (auxiliary data hash "
                                    <> hex independent
                                    <> ")"
                                ]
            block `shouldContain` ["    1: abc"]
        it "says none when there is neither" $
            blockOf (plainView plainTx) `shouldContain` ["  metadata: none"]

-- * metadata-chunks-joined

-- | A text that does not fit one metadata string, with characters of one to four bytes.
genLong :: Gen Text
genLong = do
    chars <- listOf1 (elements ("abcdefghij XYZ09-_é€漢😀" :: String))
    let text = T.pack chars
    pure
        ( if BS.length (TE.encodeUtf8 text) > 64
            then text
            else text <> T.replicate 70 "w"
        )

-- | The text cut at character boundaries into chunks of at most 64 bytes.
chunked :: Text -> [Text]
chunked = go
  where
    go t
        | T.null t = []
        | otherwise =
            let piece = takeBytes 64 t
            in  piece : go (T.drop (T.length piece) t)
    takeBytes n t = T.pack (stayingWithin 0 (T.unpack t))
      where
        stayingWithin _ [] = []
        stayingWithin used (c : cs)
            | used + w > n = []
            | otherwise = c : stayingWithin (used + w) cs
          where
            w = BS.length (TE.encodeUtf8 (T.singleton c))

metadataChunks :: Spec
metadataChunks = describe "a metadata list of text is one text" $ do
    prop
        "the chunks of a text over 64 bytes are shown contiguous, marked joined, in order"
        $ forAll genLong
        $ \text ->
            let chunks = chunked text
                tx = withMetadata [(5, List (map S chunks))] plainTx
                block = blockOf (plainView tx)
            in  length chunks > 1
                    && all ((<= 64) . BS.length . TE.encodeUtf8) chunks
                    && T.concat chunks == text
                    ==> block
                        `shouldContain` [ "    5: "
                                            <> T.unpack text
                                            <> " (joined from "
                                            <> show (length chunks)
                                            <> " items)"
                                        ]
    it "shows a list that is not all text item by item, joined nowhere" $ do
        let tx =
                withMetadata
                    [(5, List [S "first chunk", I 7, S "last chunk"])]
                    plainTx
            block = blockOf (plainView tx)
        block `shouldContain` ["    5[0]: first chunk"]
        block `shouldContain` ["    5[1]: 7"]
        block `shouldContain` ["    5[2]: last chunk"]
        concat block `shouldSatisfy` (not . isInfixOf "joined from")
    it
        "joins every list of text, a single item included, and marks its count"
        $ do
            let tx =
                    withMetadata
                        [(5, List [S "alone"]), (6, List [S "a", S "b"])]
                        plainTx
                block = blockOf (plainView tx)
            block `shouldContain` ["    5: alone (joined from 1 item)"]
            block `shouldContain` ["    6: ab (joined from 2 items)"]
    it
        "shows a list of lists as a list, each inner list of text joined, and an empty list as empty"
        $ do
            let tx =
                    withMetadata
                        [ (5, List [List [S "a"], List [S "b", S "c"]])
                        , (6, List [])
                        ]
                        plainTx
                block = blockOf (plainView tx)
            block `shouldContain` ["    5[0]: a (joined from 1 item)"]
            block `shouldContain` ["    5[1]: bc (joined from 2 items)"]
            filter (isPrefixOf "    5: ") block `shouldBe` []
            block `shouldContain` ["    6: []"]

    it
        "shows a list of text used as a key joined and marked, as it shows a value"
        $ do
            let tx =
                    withMetadata
                        [(5, Map [(List [S "ab", S "cd"], I 1), (List [S "e"], I 2)])]
                        plainTx
                block = blockOf (plainView tx)
            block `shouldContain` ["    5.abcd (joined from 2 items): 1"]
            block `shouldContain` ["    5.e (joined from 1 item): 2"]
    it
        "shows any other list or map used as a key, its parts spelled as keys are"
        $ do
            let tx =
                    withMetadata
                        [
                            ( 5
                            , Map
                                [ (List [S "x", I 2], I 1)
                                , (Map [(S "k", B (BS.pack [0xab]))], I 3)
                                , (List [], I 4)
                                , (Map [], I 5)
                                ]
                            )
                        ]
                        plainTx
                block = blockOf (plainView tx)
            block `shouldContain` ["    5.[x, 2]: 1"]
            block `shouldContain` ["    5.{k: 0xab}: 3"]
            block `shouldContain` ["    5.[]: 4"]
            block `shouldContain` ["    5.{}: 5"]
    it "filters the text of a list used as a key" $ do
        let tx =
                withMetadata
                    [(5, Map [(List [S "a\ESC[31m", S "b\r"], I 1)])]
                    plainTx
            block = blockOf (plainView tx)
        block `shouldContain` ["    5.a [31mb  (joined from 2 items): 1"]
        concat block `shouldSatisfy` (not . any (`elem` ['\ESC', '\r']))
    it "states that committed auxiliary data carries no metadata" $ do
        let tx = withMetadata [] plainTx
            h = must "body hash" (bodyAuxHash tx)
        sectionOf "metadata" (blockOf (plainView tx))
            `shouldBe` [ "  metadata: committed by the body (auxiliary data hash "
                            <> hex h
                            <> "), carrying no metadata"
                       ]

-- * metadata-terminal-safe

-- | Text that tries every way to move a terminal, stayingWithin the 64 bytes a metadata string holds.
genHostile :: Gen Text
genHostile = do
    chars <-
        resize 12 . listOf $
            frequency
                [ (3, elements ("\ESC\n\r\NUL\DEL\b\a" :: String))
                , (2, elements ("\x202e\x200b\x2066\xfeff\x061c" :: String))
                , (1, elements ("\t" :: String))
                , (4, elements ("abcxyz 09" :: String))
                ]
    pure (T.pack ('\ESC' : chars))

metadataSafe :: Spec
metadataSafe = describe "no metadata text can move the terminal" $ do
    prop
        "values, keys, joined items and list items are shown with control and format characters replaced, and every line of the view is safe"
        $ forAll
            ((,,,) <$> genHostile <*> genHostile <*> genHostile <*> genHostile)
        $ \(key, value, chunkA, other) ->
            let tx =
                    withMetadata
                        [ (7, Map [(S key, S value)])
                        , (8, List [S chunkA, S "tail"])
                        , (9, List [S other, I 1])
                        ]
                        plainTx
                ls = plainView tx
                safe = T.unpack . independentVisible . T.pack
                block = blockOf ls
            in  conjoin
                    [ counterexample "a line is not safe" (all (\l -> safe l == l) ls)
                    , counterexample "the sanitised value is not shown" $
                        ("    7." <> safe' key <> ": " <> safe' value) `elem` block
                    , counterexample "the sanitised joined text is not shown" $
                        ("    8: " <> safe' chunkA <> "tail (joined from 2 items)")
                            `elem` block
                    , counterexample "the sanitised list item is not shown" $
                        ("    9[0]: " <> safe' other) `elem` block
                    ]
  where
    safe' = T.unpack . independentVisible

-- * names-on-input-collateral-reference-rows

-- | A script hash of 28 equal bytes.
scriptOf :: Word8 -> ByteString
scriptOf = BS.replicate 28

{- | The overlay: a script entity, a key entity, and two decoys of the other
kind: a key declared with the bytes of the script, a script declared with
the bytes of the stranger's key.
-}
declared :: [Declared]
declared =
    [ Declared "Script One" PaymentScript (scriptOf 0x11) Nothing
    , Declared
        "Fee Wallet"
        PaymentKey
        (paymentKeyHashOfAddress (addressOf fixedKey))
        Nothing
    , Declared
        "Shadow"
        PaymentScript
        (paymentKeyHashOfAddress (addressOf strangerKey))
        Nothing
    , Declared "Decoy Key" PaymentKey (scriptOf 0x11) Nothing
    , -- the blank node is labelled after the credential of another script, and
      -- declares the bytes of a third
      Declared
        "Misnamed"
        PaymentScript
        (scriptOf 0x33)
        (Just ("ps_" <> T.pack (hex (scriptOf 0x22))))
    ]

-- | The transactions that made what the targets reference.
firstProducer, secondProducer :: ConwayTx
firstProducer =
    producerOf
        1
        [ scriptOutputAt (scriptOf 0x11) 11_000_000
        , scriptOutputAt (scriptOf 0x22) 12_000_000
        , keyOutput 13_000_000
        , keyOutputOf strangerKey 14_000_000
        ]
secondProducer =
    producerOf
        2
        [ scriptOutputAt (scriptOf 0x11) 21_000_000
        , scriptOutputAt (scriptOf 0x22) 22_000_000
        , scriptOutputAt (scriptOf 0x33) 23_000_000
        ]

{- | A target whose every row can be named: it spends a script of an entity,
puts a key of an entity as collateral, references a script of an entity and
returns the collateral to it.
-}
namedTarget :: ConwayTx
namedTarget =
    targetOf
        ( References
            [outRef firstProducer 0]
            [outRef firstProducer 2]
            [outRef secondProducer 0]
        )
        [keyOutput 5_000_000]
        & withCollateralReturn (scriptOutputAt (scriptOf 0x11) 3_000_000)

{- | A target whose no row can be named: a script nothing declares, the
key of a stranger that only a script of the other kind declares.
-}
unnamedTarget :: ConwayTx
unnamedTarget =
    targetOf
        ( References
            [outRef firstProducer 1]
            [outRef firstProducer 3]
            [outRef secondProducer 1]
        )
        [keyOutput 5_000_000]
        & withCollateralReturn (scriptOutputAt (scriptOf 0x22) 3_000_000)

{- | A target that spends a script no entity declares, and one whose entity
has an identifier node named after the first and declares other bytes.
-}
nodeNamedTarget :: ConwayTx
nodeNamedTarget =
    targetOf
        (References [outRef firstProducer 1, outRef secondProducer 2] [] [])
        [keyOutput 5_000_000]

-- | The blocks of the two targets in a bundle that resolves them, named by the overlay.
namingViews :: IO ([String], [String], [String])
namingViews = withTempDir "names" $ \dir -> do
    package <- namingPackage dir declared
    let view target =
            blockOf
                ( bundleView
                    (Just package)
                    (v2Bundle [target] [firstProducer, secondProducer])
                )
    pure (view namedTarget, view unnamedTarget, view nodeNamedTarget)

namedRows :: Spec
namedRows = beforeAll namingViews
    $ describe
        "rows carry the label of the entity that declares their credential"
    $ do
        forM_ rowKinds $ \(kind, section, wanted, bare) ->
            it
                ( kind
                    <> " rows: named when an entity declares the credential, not otherwise"
                )
                $ \(named, unnamed, _) -> do
                    let withLabel = sectionOf section named
                        without = sectionOf section unnamed
                    withLabel `shouldSatisfy` any (isInfixOf " ADA")
                    without `shouldSatisfy` any (isInfixOf " ADA")
                    withLabel `shouldSatisfy` any (isInfixOf ("(" <> wanted <> ")"))
                    -- the row with nothing to name it says so, and no label
                    without `shouldBe` bare
        it
            "names by the kind of the identifier: a key declared with a script's bytes does not name the script, a script declared with a key's bytes does not name the key"
            $ \(named, unnamed, _) -> do
                -- the rows are there, and carry the label of the right kind
                concat (sectionOf "inputs" named)
                    `shouldSatisfy` isInfixOf "(Script One)"
                concat (sectionOf "collateral inputs" named)
                    `shouldSatisfy` isInfixOf "(Fee Wallet)"
                concat (sectionOf "collateral inputs" unnamed)
                    `shouldSatisfy` isInfixOf " ADA"
                concat named `shouldSatisfy` (not . isInfixOf "Decoy Key")
                concat unnamed `shouldSatisfy` (not . isInfixOf "Shadow")
                concat unnamed `shouldSatisfy` (not . isInfixOf "Decoy Key")
        it
            "names by the bytes an identifier declares, never by the name of its node"
            $ \(_, _, nodes) -> do
                let rows = drop 1 (sectionOf "inputs" nodes)
                    rowOf ref = filter (isInfixOf ref) rows
                rowOf (refOf (outRef firstProducer 1))
                    `shouldBe` [bareReference firstProducer 1 other "12"]
                rowOf (refOf (outRef secondProducer 2)) `shouldSatisfy` \case
                    [row] -> "(Misnamed)" `isInfixOf` row
                    _ -> False
  where
    other = scriptAddress (scriptOf 0x22)
    bareReference producer n address ada =
        "    "
            <> refOf (outRef producer n)
            <> " "
            <> spelled address
            <> " (unnamed) "
            <> ada
            <> ".000000 ADA, 0 assets"
    rowKinds =
        [
            ( "input"
            , "inputs"
            , "Script One"
            ,
                [ "  inputs: 1"
                , bareReference firstProducer 1 other "12"
                ]
            )
        ,
            ( "collateral input"
            , "collateral inputs"
            , "Fee Wallet"
            ,
                [ "  collateral inputs: 1"
                , bareReference firstProducer 3 (addressOf strangerKey) "14"
                ]
            )
        ,
            ( "collateral return"
            , "collateral return"
            , "Script One"
            ,
                [ "  collateral return: "
                    <> spelled other
                    <> " (unnamed) 3.000000 ADA, 0 assets"
                ]
            )
        ,
            ( "reference input"
            , "reference inputs"
            , "Script One"
            ,
                [ "  reference inputs: 1 (read, not spent)"
                , bareReference secondProducer 1 other "22"
                ]
            )
        ]

-- * required-signers-named

namedSigners :: Spec
namedSigners = describe
    "a required signer carries the label of the entity that declares its key hash"
    $ do
        let fee = paymentKeyHashOfAddress (addressOf fixedKey)
            stranger = paymentKeyHashOfAddress (addressOf strangerKey)
            other = BS.replicate 28 0x44
            tx = withRequiredSigners [fee, stranger, other] plainTx
        it "names the one an entity declares, and no other" $
            withTempDir "names" $ \dir -> do
                package <- namingPackage dir declared
                let signers =
                        sectionOf
                            "required signers"
                            (blockOf (bundleView (Just package) (v1Bundle [tx])))
                signers `shouldContain` ["  required signers: 3"]
                let row h = filter (isPrefixOf ("    " <> hex h)) signers
                row fee
                    `shouldBe` [ "    "
                                    <> hex fee
                                    <> " (Fee Wallet) [bundle signer 1]"
                               ]
                -- the stranger's key hash is declared only as a script: the kind differs
                let unlisted h =
                        "    "
                            <> hex h
                            <> " (unnamed) [not in the bundle's signer list]"
                row stranger `shouldBe` [unlisted stranger]
                row other `shouldBe` [unlisted other]
                concat signers `shouldSatisfy` (not . isInfixOf "Shadow")
        it "shows the hashes unnamed when there is no rule set" $ do
            let signers = sectionOf "required signers" (blockOf (plainView tx))
            let row (h, place) =
                    "    " <> hex h <> " (unnamed) [" <> place <> "]"
                unlisted = "not in the bundle's signer list"
            signers
                `shouldBe` ( "  required signers: 3"
                                : map
                                    row
                                    ( sortOn
                                        fst
                                        [ (fee, "bundle signer 1")
                                        , (stranger, unlisted)
                                        , (other, unlisted)
                                        ]
                                    )
                           )

-- * unresolved rows

unresolvedRows :: Spec
unresolvedRows = describe "a reference nothing in the bundle resolves says so" $ do
    let spent = fundingN 1
        collateral = fundingN 2
        referenced = fundingN 3
        target = targetOf (References [spent] [collateral] [referenced]) []
    it
        "says unresolved on every row of inputs, collateral and references of a bundle without producers"
        $ do
            let block = blockOf (plainView target)
            forM_
                [ ("inputs", spent)
                , ("collateral inputs", collateral)
                , ("reference inputs", referenced)
                ]
                $ \(section, ref) ->
                    sectionOf section block
                        `shouldContain` ["    " <> refOf ref <> ": unresolved"]
    it
        "names the address of a reference that resolves, and says unresolved of none"
        $ do
            let resolved = namedTarget
                block =
                    blockOf
                        ( bundleView
                            Nothing
                            (v2Bundle [resolved] [firstProducer, secondProducer])
                        )
            concat block `shouldSatisfy` (not . isInfixOf "unresolved")
            sectionOf "inputs" block
                `shouldSatisfy` any (isInfixOf (refOf (outRef firstProducer 0)))

-- * validity-interval-both-bounds

validity :: Spec
validity = describe "the validity interval" $ do
    let lines' from until' = blockOf (plainView (withValidity from until' plainTx))
        -- these bundles are of a development network, which has no dates
        dated =
            "; the date cannot be established offline on a development network)"
        fromSlot = "  valid from: slot 100 (inclusive" <> dated
        untilSlot = "  valid until: before slot 200 (exclusive" <> dated
    it "shows both bounds" $ do
        let block = lines' (Just 100) (Just 200)
        block `shouldContain` [fromSlot]
        block `shouldContain` [untilSlot]
    it "states an absent upper bound as absent" $ do
        let block = lines' (Just 100) Nothing
        block `shouldContain` [fromSlot]
        block `shouldContain` ["  valid until: no deadline"]
    it "states an absent lower bound as absent" $ do
        let block = lines' Nothing (Just 200)
        block `shouldContain` ["  valid from: any time"]
        block `shouldContain` [untilSlot]
    it "states both as absent" $ do
        let block = lines' Nothing Nothing
        block `shouldContain` ["  valid from: any time"]
        block `shouldContain` ["  valid until: no deadline"]

-- * absence-stated

absence :: Spec
absence = describe "every section has a line when it is empty" $ do
    it
        "says none of every empty section, once per transaction, in each of two transactions"
        $ do
            let ls =
                    viewOf
                        [ plainTx
                        , withValidity Nothing Nothing plainTx & withInputs [funding 2]
                        ]
                blocks = blocksOf ls
            length blocks `shouldBe` 2
            forM_ blocks $ \block ->
                forM_ emptySections $ \line ->
                    length (filter (== line) block) `shouldBe` 1
  where
    emptySections =
        [ "  metadata: none"
        , "  required signers: none"
        , "  reference inputs: none"
        , "  collateral inputs: none"
        , "  total collateral: none"
        , "  collateral return: none"
        , "  certificates: none"
        , "  withdrawals: none"
        , "  witness scripts: none"
        , "  redeemers: none"
        ]

-- * redeemers-shown-with-purpose

-- | A constructor index of each encoding: the compact tags, the tags of 7 to 127, the extended form, and the whole of Word64.
genTag :: Gen Integer
genTag =
    oneof
        [ choose (0, 6)
        , choose (7, 127)
        , choose (128, 100_000)
        , choose (2 ^ (63 :: Int) - 2, 2 ^ (63 :: Int) + 2)
        , choose (2 ^ (64 :: Int) - 6, 2 ^ (64 :: Int) - 1)
        ]

-- | Plutus data of a bounded size, every constructor of it.
genData :: Int -> Gen PLC.Data
genData size
    | size <= 0 = leaf
    | otherwise =
        frequency
            [ (2, leaf)
            ,
                ( 2
                , PLC.Constr
                    <$> genTag
                    <*> resize 3 (listOf (genData (size - 1)))
                )
            , (1, PLC.List <$> resize 3 (listOf (genData (size - 1))))
            ,
                ( 1
                , PLC.Map
                    <$> resize 3 (listOf ((,) <$> genData (size - 1) <*> genData (size - 1)))
                )
            ]
  where
    leaf =
        oneof
            [ PLC.I <$> arbitrary
            , PLC.B . BS.pack <$> resize 6 (listOf arbitrary)
            ]

redeemers :: Spec
redeemers = describe "redeemers are shown with their purpose" $ do
    let refs = [fundingN 5, fundingN 3, fundingN 4]
        sorted = Set.toAscList (Set.fromList refs)
        policy = BS.replicate 28 0x66
        account = BS.replicate 28 0x77
        tx =
            plainTx
                & withInputs refs
                & withMint policy
                & withWithdrawal account
                & withRedeemers
                    [ (Spend 0, PLC.I 11, (101, 201))
                    , (Spend 2, PLC.I 12, (102, 202))
                    , (Mint 0, PLC.I 13, (103, 203))
                    , (Reward 0, PLC.I 14, (104, 204))
                    , (Certify 3, PLC.I 15, (105, 205))
                    , (Vote 2, PLC.I 16, (106, 206))
                    , (Propose 1, PLC.I 17, (107, 207))
                    ]
        block = blockOf (plainView tx)
        shown = sectionOf "redeemers" block
        row target datum units =
            filter (isPrefixOf ("    " <> target <> ": ")) shown
                `shouldSatisfy` \case
                    [line] -> (datum `isInfixOf` line) && (units `isSuffixOf` line)
                    _ -> False
    it
        "says how many there are, and that they are shown as carried and not checked against the script integrity hash"
        $ shown `shouldSatisfy` \case
            header : _ ->
                "  redeemers: 7 " `isPrefixOf` header
                    && "not checked against the script integrity hash" `isInfixOf` header
            [] -> False
    it
        "points a spend redeemer at the input of its index in the ledger's order of inputs"
        $ do
            row
                ("spend " <> refOf (must "first input" (listToMaybe sorted)))
                "11"
                "(mem 101, steps 201)"
            row ("spend " <> refOf (sorted !! 2)) "12" "(mem 102, steps 202)"
    it "points a mint redeemer at the policy" $
        row
            ("mint " <> hex (BS.replicate 28 0x66))
            "13"
            "(mem 103, steps 203)"
    it "points a reward redeemer at the reward account" $
        row
            ("reward " <> T.unpack (rewardAccountText account) <> " (unnamed)")
            "14"
            "(mem 104, steps 204)"
    it "gives the index of the other purposes" $ do
        row "certifying 3" "15" "(mem 105, steps 205)"
        row "voting 2" "16" "(mem 106, steps 206)"
        row "proposing 1" "17" "(mem 107, steps 207)"
    it
        "renders a map as a map, a list as a list, and shows an empty map and an empty list"
        $ do
            let datum =
                    PLC.Constr
                        3
                        [ PLC.Map []
                        , PLC.List []
                        , PLC.Map [(PLC.I 1, PLC.B (BS.pack [0x61, 0x62]))]
                        , PLC.List [PLC.I 1, PLC.I (-2)]
                        , PLC.Constr 0 []
                        ]
                one = plainTx & withRedeemers [(Spend 0, datum, (1, 2))]
                rows = drop 1 (sectionOf "redeemers" (blockOf (plainView one)))
            renderData datum
                `shouldBe` "Constr 3 [{}, [], {1: 0x6162}, [1, -2], Constr 0 []]"
            rows
                `shouldBe` [ "    spend "
                                <> refOf (funding 1)
                                <> ": Constr 3 [{}, [], {1: 0x6162}, [1, -2], Constr 0 []] (mem 1, steps 2)"
                           ]
    it
        "keeps a constructor index of any size, up to the largest of 64 bits"
        $ do
            let datum =
                    PLC.Constr
                        (2 ^ (64 :: Int) - 1)
                        [PLC.Constr (2 ^ (63 :: Int)) [], PLC.Constr 128 []]
                one = plainTx & withRedeemers [(Spend 0, datum, (1, 2))]
                rows = drop 1 (sectionOf "redeemers" (blockOf (plainView one)))
            rows
                `shouldBe` [ "    spend "
                                <> refOf (funding 1)
                                <> ": Constr 18446744073709551615 [Constr 9223372036854775808 [], Constr 128 []] (mem 1, steps 2)"
                           ]
    prop
        "renders any plutus data exactly as its structure says: constructors, maps, lists, integers and bytes"
        $ forAll (genData 3)
        $ \datum ->
            let one = plainTx & withRedeemers [(Spend 0, datum, (1, 2))]
                rows = drop 1 (sectionOf "redeemers" (blockOf (plainView one)))
            in  rows
                    === [ "    spend "
                            <> refOf (funding 1)
                            <> ": "
                            <> renderData datum
                            <> " (mem 1, steps 2)"
                        ]

-- * view-from-decoded-transaction

fromTheBody :: Spec
fromTheBody = describe
    "the new rows come from the decoded transaction, never from the builder"
    $ it
        "shows none of what the effects claim of required signers, collateral, metadata or validity, and shows the body's"
    $ do
        let fee = paymentKeyHashOfAddress (addressOf fixedKey)
            tx =
                plainTx
                    & withRequiredSigners [fee]
                    & withTotalCollateral 2_171_684
                    & withValidity Nothing (Just 5000)
            lies =
                [ "requires the signature of 00112233445566778899aabbccddeeff00112233445566778899aabb"
                , "total collateral 999999999 lovelace"
                , "metadata: forged note"
                , "invalid hereafter 1"
                ]
            block =
                blockOf
                    (bundleView Nothing (bundleWithEffects (map T.pack lies) [tx]))
        concat block `shouldSatisfy` (not . isInfixOf "00112233445566778899")
        concat block `shouldSatisfy` (not . isInfixOf "999999999")
        concat block `shouldSatisfy` (not . isInfixOf "forged note")
        block `shouldContain` ["  total collateral: 2.171684 ADA"]
        block
            `shouldContain` [ "  valid until: before slot 5000 (exclusive; the date cannot be established offline on a development network)"
                            ]
        sectionOf "required signers" block
            `shouldContain` ["    " <> hex fee <> " (unnamed) [bundle signer 1]"]
