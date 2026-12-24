{- |
Module      : Cardano.Wallet.Tools.Wallet.SignBundleSpec
Description : sign BUNDLE writes one witness per transaction, or nothing
License     : Apache-2.0

Every signature is checked against the body hash the ledger computes for
the transaction the bundle file holds, by the signing primitive, and a
flipped signature is run through the same check as its control. What the
signer sees is compared with the ledger's decoding of the bodies, not
with what the bundle says. The program is run as a process, on a
passphrase from a descriptor, never from a terminal.
-}
module Cardano.Wallet.Tools.Wallet.SignBundleSpec (spec) where

import Cardano.Crypto.DSIGN (rawDeserialiseSignKeyDSIGN)
import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Api.Tx (bodyTxL, txIdTx, witsTxL)
import Cardano.Ledger.Api.Tx.AuxData (Metadatum (..))
import Cardano.Ledger.Api.Tx.Body
    ( collateralInputsTxBodyL
    , inputsTxBodyL
    , referenceInputsTxBodyL
    )
import Cardano.Ledger.Api.Tx.Wits
    ( AsIx (..)
    , rdmrsTxWitsL
    , unRedeemers
    )
import Cardano.Ledger.BaseTypes (TxIx (..))
import Cardano.Ledger.Conway.Scripts (ConwayPlutusPurpose (..))
import Cardano.Ledger.Core (extractHash)
import Cardano.Ledger.Plutus.Data (getPlutusData)
import Cardano.Ledger.Plutus.ExUnits (ExUnits (..))
import Cardano.Ledger.TxIn (TxId (..), TxIn (..))
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , BundleTransaction (..)
    , Producer (..)
    , decodeBundle
    , encodeBundle
    )
import Cardano.Wallet.Tools.Ledger.Envelope
    ( TextEnvelope (..)
    , decodeTransactionEnvelope
    , decodeWitnessEnvelope
    , encodeTextEnvelope
    )
import Cardano.Wallet.Tools.Ledger.Witness (detachedWitness)
import Cardano.Wallet.Tools.Sign
    ( DetachedWitness (..)
    , encodeShelleyWitnessEnvelope
    )
import Codec.Binary.Bech32 qualified as Bech32
import Control.Monad (forM, forM_)
import Data.Bifunctor (first)

import Data.ByteString qualified as BS
import Data.List
    ( findIndex
    , isInfixOf
    , isPrefixOf
    , nub
    , partition
    , sort
    )
import Data.List.NonEmpty (NonEmpty (..), toList)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set qualified as Set
import Data.Text qualified as T
import Lens.Micro ((^.))
import Support.BeforeSigning (asBefore)
import Support.Ledger
import Support.Offline
import Support.Rules (assetFlowRows)
import Support.SignView
import Support.SignViewFlow (adaFigure)
import Support.Vault (publicOf, withTempDir)
import Support.Wallet
import System.Directory
    ( createDirectory
    , doesPathExist
    , listDirectory
    )
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (createSymbolicLink)
import Test.Hspec

-- | A directory with the bundle of Singular, and a vault of its key.
withStage :: (FilePath -> FilePath -> FilePath -> IO a) -> IO a
withStage action = withTempDir "sign" $ \dir -> do
    let bundle = dir </> "bundle.json"
        vault = dir </> "stage.age"
    singularBundle >>= BS.writeFile bundle
    singularKey >>= writeVaultFrom vault secretText
    action dir bundle vault

signArgs :: FilePath -> FilePath -> [String]
signArgs bundle vault =
    ["sign", bundle, "--signing-key-vault", vault, "--passphrase-fd", "3"]

witnessPath :: FilePath -> BundleTx -> FilePath
witnessPath dir t = dir </> hexOf (btxIdentity t) <> ".witness"

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SignBundle: offline signing of a bundle"
        $ do
            writes
            refuses
            seen
            treasury
            signer
            crossReader

writes :: Spec
writes = describe "the witnesses it writes" $ do
    it
        "one per transaction, named by its identity, next to the bundle, listed on standard output"
        $ withStage
        $ \dir bundle vault -> do
            txs <- singularBundle >>= bundleTransactions'
            length txs `shouldBe` 2
            run <- cwtOn dir (signArgs bundle vault)
            runExit run `shouldBe` ExitSuccess
            lines (runOut run) `shouldBe` map (witnessPath dir) txs
            listDirectory dir
                >>= ( `shouldMatchList`
                        ( ["bundle.json", "stage.age", "passphrase"]
                            <> map (\t -> hexOf (btxIdentity t) <> ".witness") txs
                        )
                    )
    it
        "each file holds the raw pair of key and signature, and the signature verifies against the body hash, the indefinite-length body included"
        $ withStage
        $ \dir bundle vault -> do
            txs <- singularBundle >>= bundleTransactions'
            secret <- singularSecret
            run <- cwtOn dir (signArgs bundle vault)
            runExit run `shouldBe` ExitSuccess
            forM_ txs $ \t -> do
                Right witness <- readWitnessFile (witnessPath dir t)
                detachedWitnessVKey witness `shouldBe` publicOf secret
                witnessVerifies (btxTx t) witness `shouldBe` True
                -- the instrument can fail: the same check refuses a flipped signature
                witnessVerifies (btxTx t) (flipped witness) `shouldBe` False
    it "the second transaction is one the sign-tx pipe cannot attach to" $ do
        txs <- singularBundle >>= bundleTransactions'
        run <-
            viaCwt
                [ "sign-tx"
                , "--signing-key"
                , "test/fixtures/bundle/singular-registry-create.skey"
                ]
                (hexOf (btxCbor (txs !! 1)))
        runExit run `shouldBe` ExitFailure 21
    it "equals the witness of the ledger path for the same key" $
        withStage $ \dir bundle vault -> do
            txs <- singularBundle >>= bundleTransactions'
            secret <- singularSecret
            key <- maybe (fail "key") pure (rawDeserialiseSignKeyDSIGN secret)
            run <- cwtOn dir (signArgs bundle vault)
            runExit run `shouldBe` ExitSuccess
            forM_ txs $ \t ->
                readWitnessFile (witnessPath dir t)
                    `shouldReturn` Right (detachedWitness key (btxTx t))
    it "writes into --out, creating the directory, and prints those paths" $
        withStage $ \dir bundle vault -> do
            txs <- singularBundle >>= bundleTransactions'
            let out = dir </> "out" </> "deeper"
            run <- cwtOn dir (signArgs bundle vault <> ["--out", out])
            runExit run `shouldBe` ExitSuccess
            lines (runOut run) `shouldBe` map (witnessPath out) txs
            forM_ txs $ \t -> doesPathExist (witnessPath out t) `shouldReturn` True
            doesPathExist (witnessPath dir (headOf txs)) `shouldReturn` False
    it
        "signs a bundle of chained transactions, the second spending the first"
        $ withTempDir "sign"
        $ \dir -> do
            let bundle = dir </> "chained.json"
                vault = dir </> "fixed.age"
                txs = chainedBodies 5000
            BS.writeFile bundle (encodeBundle (bundleOf txs))
            writeVaultOf vault fixedKey
            run <- cwtOn dir (signArgs bundle vault)
            runExit run `shouldBe` ExitSuccess
            forM_ txs $ \tx -> do
                Right witness <-
                    readWitnessFile (dir </> hexOf (identityOf tx) <> ".witness")
                witnessVerifies tx witness `shouldBe` True
    it
        "signs for a vault that cwt created, when its address is the bundle's signer"
        $ withTempDir "sign"
        $ \dir -> do
            let vault = dir </> "created.age"
                bundle = dir </> "own.json"
                txs = chainedBodies 5000
            made <-
                cwtOn
                    dir
                    [ "create"
                    , "--out"
                    , vault
                    , "--network-magic"
                    , "42"
                    , "--passphrase-fd"
                    , "3"
                    ]
            runExit made `shouldBe` ExitSuccess
            let address = T.strip (T.pack (runOut made))
            BS.writeFile
                bundle
                (encodeBundle ((bundleOf txs){bundleSigners = address :| []}))
            run <- cwtOn dir (signArgs bundle vault)
            runExit run `shouldBe` ExitSuccess
            length (lines (runOut run)) `shouldBe` 2

refuses :: Spec
refuses = describe "what it refuses" $ do
    it
        "a vault whose key is not among the bundle's signers, and writes nothing"
        $ withStage
        $ \dir bundle _ -> do
            let stranger = dir </> "stranger.age"
            writeVaultOf stranger strangerKey
            run <- cwtOn dir (signArgs bundle stranger)
            runExit run `shouldBe` ExitFailure 25
            runOut run `shouldBe` ""
            runErr run `shouldSatisfy` isInfixOf "not among the bundle's signers"
            listDirectory dir
                >>= ( `shouldMatchList`
                        ["bundle.json", "stage.age", "passphrase", "stranger.age"]
                    )
    it
        "an existing witness file, before writing any other, leaving it as it was"
        $ withStage
        $ \dir bundle vault -> do
            txs <- singularBundle >>= bundleTransactions'
            let second = witnessPath dir (txs !! 1)
            BS.writeFile second "someone else's file"
            run <- cwtOn dir (signArgs bundle vault)
            runExit run `shouldBe` ExitFailure 25
            runOut run `shouldBe` ""
            runErr run `shouldSatisfy` isInfixOf second
            doesPathExist (witnessPath dir (headOf txs)) `shouldReturn` False
            BS.readFile second `shouldReturn` "someone else's file"
    it
        "a symbolic link where a witness would go, as an existing file, writing nothing through it"
        $ withStage
        $ \dir bundle vault -> do
            txs <- singularBundle >>= bundleTransactions'
            let target = dir </> "elsewhere"
            createSymbolicLink target (witnessPath dir (txs !! 1))
            run <- cwtOn dir (signArgs bundle vault)
            runExit run `shouldBe` ExitFailure 25
            runOut run `shouldBe` ""
            doesPathExist target `shouldReturn` False
            doesPathExist (witnessPath dir (headOf txs)) `shouldReturn` False
    it
        "a bundle whose own checks fail, naming the check, before any passphrase is read"
        $ withStage
        $ \dir _ vault -> do
            raw <- singularBundle
            let tampered = dir </> "tampered.json"
            BS.writeFile tampered (tamperJson flipFirstIdentity raw)
            run <-
                cwtWith
                    []
                    "/dev/null"
                    [ "sign"
                    , tampered
                    , "--signing-key-vault"
                    , vault
                    , "--passphrase-fd"
                    , "900"
                    ]
            runExit run `shouldBe` ExitFailure 25
            runOut run `shouldBe` ""
            runErr run `shouldSatisfy` isInfixOf "identity:"
            runErr run `shouldSatisfy` (not . isInfixOf "descriptor")
    it "a bundle file that is not there, with its own status" $
        withStage $ \dir _ vault -> do
            run <- cwtOn dir (signArgs (dir </> "none.json") vault)
            runExit run `shouldBe` ExitFailure 25
            runOut run `shouldBe` ""
            runErr run `shouldSatisfy` isInfixOf "none.json"

seen :: Spec
seen = describe "the network, and what the signer sees" $ do
    forM_ [("flag", True), ("variable", False)] $ \(label, byFlag) ->
        it
            ( "refuses a network setting that differs from the bundle's, from the "
                <> label
                <> ", naming both, before any passphrase"
            )
            $ withStage
            $ \dir bundle vault -> do
                let env = [("CWT_NETWORK_MAGIC", "31337") | not byFlag]
                    flag = if byFlag then ["--network-magic", "31337"] else []
                run <-
                    cwtWith
                        env
                        "/dev/null"
                        ( [ "sign"
                          , bundle
                          , "--signing-key-vault"
                          , vault
                          , "--passphrase-fd"
                          , "900"
                          ]
                            <> flag
                        )
                runExit run `shouldBe` ExitFailure 25
                runOut run `shouldBe` ""
                runErr run `shouldSatisfy` isInfixOf "31337"
                runErr run `shouldSatisfy` isInfixOf "42"
                runErr run `shouldSatisfy` (not . isInfixOf "descriptor")
                listDirectory dir
                    >>= (`shouldMatchList` ["bundle.json", "stage.age"])
    it
        "refuses a network setting from the configuration file that differs, naming both"
        $ withStage
        $ \dir bundle vault -> do
            let config = dir </> "config.yaml"
            writeFile config "network-magic: 31337\n"
            run <-
                cwtWith
                    []
                    "/dev/null"
                    [ "--wallet-config"
                    , config
                    , "sign"
                    , bundle
                    , "--signing-key-vault"
                    , vault
                    , "--passphrase-fd"
                    , "900"
                    ]
            runExit run `shouldBe` ExitFailure 25
            runErr run `shouldSatisfy` isInfixOf "31337"
            runErr run `shouldSatisfy` isInfixOf "42"
    it "signs when the network setting is the bundle's" $
        withStage $ \dir bundle vault -> do
            run <- cwtOn dir (signArgs bundle vault <> ["--network-magic", "42"])
            runExit run `shouldBe` ExitSuccess
    it
        "refuses the development passphrase variable for a bundle of a public network, before the vault is read"
        $ withStage
        $ \dir _ _ -> do
            let publicBundle = dir </> "public.json"
            BS.readFile treasuryBundleFile >>= BS.writeFile publicBundle
            run <-
                cwtWith
                    [("CWT_PASSPHRASE", "weak")]
                    "/dev/null"
                    [ "sign"
                    , publicBundle
                    , "--signing-key-vault"
                    , dir </> "no-such-vault.age"
                    ]
            runExit run `shouldBe` ExitFailure 25
            runOut run `shouldBe` ""
            runErr run `shouldSatisfy` isInfixOf "CWT_PASSPHRASE"
            runErr run `shouldSatisfy` isInfixOf "mainnet"
    it
        "shows, before it asks for the passphrase, what each transaction pays, from the decoded bodies, in order"
        $ withStage
        $ \_ bundle vault -> do
            txs <- singularBundle >>= bundleTransactions'
            listed <- signersOf <$> (singularBundle >>= decoded)
            -- the descriptor is not open: the refusal comes after the view
            run <-
                cwtWith
                    []
                    "/dev/null"
                    [ "sign"
                    , bundle
                    , "--signing-key-vault"
                    , vault
                    , "--passphrase-fd"
                    , "900"
                    ]
            runExit run `shouldBe` ExitFailure 25
            runOut run `shouldBe` ""
            let err = runErr run
                blocks = viewBlocks (lines err)
            -- one block per transaction, in the order of the bundle; each
            -- block says what its transaction pays and names no other
            length blocks `shouldBe` length txs
            forM_ (zip txs blocks) $ \(t, block) -> do
                let (fee, outputs) = outputsSeen (btxTx t)
                    text = unlines block
                    others = [u | u <- txs, btxIdentity u /= btxIdentity t]
                headOfLines block `shouldSatisfy` isInfixOf (hexOf (btxIdentity t))
                text
                    `shouldSatisfy` isInfixOf
                        ("fee " <> adaFigure (fromIntegral fee) <> " ADA")
                filter (isPrefixOf "  output ") block
                    `shouldBe` zipWith (outputRowOf listed) [0 ..] outputs
                forM_ (assetFlowRows (btxTx t)) $ \row ->
                    block `shouldContain` ["  " <> row]
                forM_ (btxEffects t) $ \effect ->
                    text `shouldSatisfy` (not . isInfixOf (T.unpack effect))
                -- another transaction of the bundle is named only as the
                -- producer of a reference this one makes: the references
                -- on rows that begin with its identity are exactly those
                -- of this transaction's own decoded body that name it
                forM_ others $ \u -> do
                    let named = hexOf (btxIdentity u) <> "#"
                        (rows, rest) =
                            partition (isPrefixOf ("    " <> named)) block
                        shown = map (takeWhile (\c -> c /= ' ' && c /= ':') . drop 4) rows
                        owned = filter (isPrefixOf named) (ownReferences (btxTx t))
                    sort (nub shown) `shouldBe` sort (nub owned)
                    forM_ rest $ \row ->
                        row `shouldSatisfy` (not . isInfixOf (hexOf (btxIdentity u)))
            -- the view comes before the refusal that the passphrase caused
            lines err `shouldSatisfy` viewThenRefusal
    it
        "shows the true outputs of a bundle whose effects lie, and nothing of the lie"
        $ withTempDir "sign"
        $ \dir -> do
            let bundle = dir </> "lying.json"
                vault = dir </> "fixed.age"
                tx = headOf (chainedBodies 5000)
                lie = "pays 1 lovelace to addr_test1qlyingaddress"
                honest = bundleOf [tx]
                lying =
                    honest
                        { bundleTransactions =
                            (headOf (toList (bundleTransactions honest))){bundleTxEffects = [lie]}
                                :| []
                        }
            BS.writeFile bundle (encodeBundle lying)
            writeVaultOf vault fixedKey
            run <- cwtOn dir (signArgs bundle vault)
            runExit run `shouldBe` ExitSuccess
            let (_, outputs) = outputsSeen tx
                err = runErr run
            forM_ outputs $ \(address, lovelace, _) -> do
                err `shouldSatisfy` isInfixOf (T.unpack address)
                err
                    `shouldSatisfy` isInfixOf
                        (adaFigure (fromIntegral lovelace) <> " ADA")
            -- what the builder says about its transaction is not shown
            err `shouldSatisfy` (not . isInfixOf "qlyingaddress")

signer :: Spec
signer = describe "which signer signed" $ do
    it "states the vault and no identity on standard error" $
        withStage $ \dir bundle vault -> do
            run <- cwtOn dir (signArgs bundle vault)
            runExit run `shouldBe` ExitSuccess
            runErr run
                `shouldSatisfy` isInfixOf
                    ( "cwt: signing with vault "
                        <> vault
                        <> ", no identity, bundle signer 1\n"
                    )
    it "states a key file when one is named" $
        withStage $ \dir bundle _ -> do
            run <-
                cwtOn
                    dir
                    [ "sign"
                    , bundle
                    , "--signing-key"
                    , "test/fixtures/bundle/singular-registry-create.skey"
                    ]
            runExit run `shouldBe` ExitSuccess
            runErr run
                `shouldSatisfy` isInfixOf
                    "cwt: signing with key file test/fixtures/bundle/singular-registry-create.skey, bundle signer 1\n"
    it
        "lets a signer named on the command line win over the vault the environment names"
        $ withStage
        $ \dir bundle _ -> do
            let stranger = dir </> "stranger.age"
            writeVaultOf stranger strangerKey
            secret <- passphraseFile dir secretText
            run <-
                cwtWith
                    [("CWT_SIGNING_KEY_VAULT", stranger)]
                    secret
                    [ "sign"
                    , bundle
                    , "--signing-key"
                    , "test/fixtures/bundle/singular-registry-create.skey"
                    ]
            runExit run `shouldBe` ExitSuccess
            runErr run `shouldSatisfy` isInfixOf "key file"
            runErr run `shouldSatisfy` (not . isInfixOf stranger)

crossReader :: Spec
crossReader = describe "a bundle another writer wrote" $ do
    it
        "is signed whether the state token is null, absent or text, with the same witnesses"
        $ withTempDir "sign"
        $ \dir -> do
            raw <- singularBundle
            let vaultPath = dir </> "stage.age"
            singularKey >>= writeVaultFrom vaultPath secretText
            outputs <- forM
                [("null", id), ("absent", dropStateToken), ("text", textStateToken)]
                $ \(name, change) -> do
                    let sub = dir </> name
                    createDirectory sub
                    BS.writeFile (sub </> "bundle.json") (tamperJson change raw)
                    run <- cwtOn dir (signArgs (sub </> "bundle.json") vaultPath)
                    runExit run `shouldBe` ExitSuccess
                    forM (lines (runOut run)) BS.readFile
            case outputs of
                [a, b, c] -> (b, c) `shouldBe` (a, a)
                _ -> expectationFailure "three runs"
    it
        "has its witness accepted back by the reader of witnesses, also when wrapped in the key-witness tag"
        $ withStage
        $ \dir bundle vault -> do
            txs <- singularBundle >>= bundleTransactions'
            run <- cwtOn dir (signArgs bundle vault)
            runExit run `shouldBe` ExitSuccess
            forM_ txs $ \t -> do
                Right plain <- readWitnessFile (witnessPath dir t)
                written <- BS.readFile (witnessPath dir t)
                decodeWitnessEnvelope written `shouldBe` Right plain
                let wrapped =
                        encodeTextEnvelope
                            TextEnvelope
                                { envelopeType = "TxWitness ConwayEra"
                                , envelopeDescription = "Key Witness ShelleyEra"
                                , envelopeCborHex =
                                    hexTextOf (encodeShelleyWitnessEnvelope plain)
                                }
                decodeWitnessEnvelope wrapped `shouldBe` Right plain

{- | The lines of a signer's view cut into one block per transaction: each
starts at its header line and ends before the next header or the first
line that is not indented.
-}
viewBlocks :: [String] -> [[String]]
viewBlocks ls = case dropWhile (not . isPrefixOf "transaction ") ls of
    [] -> []
    header : rest ->
        let (body, more) = break (isPrefixOf "transaction ") rest
        in  (header : takeWhile (isPrefixOf "  ") body) : viewBlocks more

-- | A bundle's bytes, decoded.
decoded :: BS.ByteString -> IO Bundle
decoded = either (fail . show) pure . decodeBundle

-- | The bundle's signer list, in its order.
signersOf :: Bundle -> [T.Text]
signersOf = toList . bundleSigners

{- | The row of an output no rule set names: its address, its place when
it is a listed signer's, its ADA and its number of assets.
-}
outputRowOf :: [T.Text] -> Int -> (T.Text, Integer, Int) -> String
outputRowOf listed index (address, lovelace, assets) =
    "  output "
        <> show index
        <> ": "
        <> T.unpack address
        <> " (unnamed)"
        <> concat
            [ " [bundle signer " <> show place <> "]"
            | (place, entry) <- zip [1 :: Int ..] listed
            , paymentPart entry == paymentPart address
            ]
        <> " "
        <> amountsOf lovelace assets

{- | The payment credential of a bech32 address: the 28 bytes after its
header, which a signer's place is found by.
-}
paymentPart :: T.Text -> BS.ByteString
paymentPart spelling =
    either (error . show) id $ do
        (_, part) <- first show (Bech32.decodeLenient spelling)
        maybe
            (Left ("no bytes: " <> T.unpack spelling))
            (Right . BS.take 28 . BS.drop 1)
            (Bech32.dataPartToBytes part)

-- | The amounts that end a row.
amountsOf :: Integer -> Int -> String
amountsOf lovelace assets =
    adaFigure lovelace
        <> " ADA, "
        <> show assets
        <> (if assets == 1 then " asset" else " assets")

{- | The row of the fee wallet's input of the treasury transaction, which
is its collateral too: the reference the body gives, the bundle's third
signer, and the amounts of the output the reference's producer made.
-}
feeWalletRow :: IO String
feeWalletRow = do
    bundle <- BS.readFile treasuryBundleFile >>= decoded
    producers <-
        mapM
            (either fail pure . decodeTransactionEnvelope . producerEnvelope)
            (fromMaybe [] (bundleProducers bundle))
    tx <- treasuryTransaction
    let made =
            Map.fromList
                [ (TxIn (txIdTx p) (TxIx n), out)
                | p <- producers
                , (n, out) <- zip [0 ..] (snd (outputsSeen p))
                ]
    collateral <-
        case Set.toList (tx ^. bodyTxL . collateralInputsTxBodyL) of
            [one] -> pure one
            _ -> fail "one collateral input expected"
    (address, lovelace, assets) <-
        maybe (fail "no producer of it") pure (Map.lookup collateral made)
    third <- case drop 2 (signersOf bundle) of
        entry : _ -> pure entry
        [] -> fail "a third signer expected"
    paymentPart third `shouldBe` paymentPart address
    pure $
        "    "
            <> refOf collateral
            <> " "
            <> T.unpack address
            <> " (unnamed) [bundle signer 3] "
            <> amountsOf lovelace assets

-- | The first line of a block.
headOfLines :: [String] -> String
headOfLines = fromMaybe "" . listToMaybe

{- | The line that refuses on the passphrase comes after every line of the
view.
-}
viewThenRefusal :: [String] -> Bool
viewThenRefusal ls =
    case ( findIndex
            (isInfixOf "cannot read the passphrase from descriptor 900")
            ls
         , [i | (i, l) <- zip [0 :: Int ..] ls, "  " `isPrefixOf` l]
         ) of
        (Just refusal, indented@(_ : _)) -> maximum indented < refusal
        _ -> False

-- * The view of the treasury transaction

{- | The standard error of @cwt sign@ on the treasury bundle and package:
a version 2 bundle of a mainnet transaction that disburses, with its rule
set. The process is run once; every row of the issue's table is looked for
in what it wrote.
-}
treasury :: Spec
treasury = beforeAll treasuryRun $
    describe "the view of the treasury transaction" $ do
        it
            "is the whole of what sign writes on standard error before it asks for the passphrase"
            $ \run -> do
                runExit run `shouldBe` ExitFailure 25
                runOut run `shouldBe` ""
                golden <- readFile treasuryGoldenFile
                asBefore (runErr run) `shouldReturn` golden
                -- the golden is not a record of a view that lost a section
                forM_ viewSections $ \section ->
                    lines golden `shouldSatisfy` any (isPrefixOf ("  " <> section <> ":"))
                -- nor of one that lost a row of a table
                tx <- treasuryTransaction
                let held =
                        map txRef (Set.toAscList (tx ^. bodyTxL . inputsTxBodyL))
                            <> map txRef (Set.toAscList (tx ^. bodyTxL . collateralInputsTxBodyL))
                            <> map txRef (Set.toAscList (tx ^. bodyTxL . referenceInputsTxBodyL))
                length held `shouldBe` 16
                forM_ held $ \ref ->
                    lines golden `shouldSatisfy` any (isPrefixOf ("    " <> ref <> " "))
        it "lists the label 1694 metadata the body commits to: the event" $
            \run -> do
                tx <- treasuryTransaction
                let h = must "body hash" (bodyAuxHash tx)
                carriedAuxHash tx `shouldBe` Just h
                viewLines run
                    `shouldContain` [ "  metadata: committed by the body (auxiliary data hash "
                                        <> hexOf h
                                        <> ")"
                                    ]
                viewLines run `shouldContain` ["    1694.body.event: disburse"]
        it "joins the description and marks it joined" $
            \run ->
                viewLines run
                    `shouldContain` [ "    1694.body.description: Disburse 409100 ADA to the Core Development scope to swap for USDM (joined from 2 items)"
                                    ]
        it "shows the destination" $
            \run ->
                viewLines run
                    `shouldContain` ["    1694.body.destination.label: core_development"]
        it "lists the two required signers" $
            \run -> do
                let signers = sectionOf "required signers" (viewLines run)
                signers `shouldSatisfy` isPrefixOf ["  required signers: 2"]
                signers
                    `shouldContain` [ "    8bd03209d227956aaf9670751e0aa2057b51c1537a43f155b24fb1c1 (unnamed) [bundle signer 1]"
                                    , "    f3ab64b0f97dcf0f91232754603283df5d75a1201337432c04d23e2e (unnamed) [bundle signer 2]"
                                    ]
        it
            "states the validity interval: no lower bound, the deadline as a date"
            $ \run -> do
                viewLines run `shouldContain` ["  valid from: any time"]
                viewLines run
                    `shouldContain` [ "  valid until: before 2026-12-25 21:44:50 UTC (slot 206668799, exclusive)"
                                    ]
        it "lists the 4 reference inputs, in the ledger's order" $
            \run -> do
                tx <- treasuryTransaction
                let refs = map txRef (Set.toAscList (tx ^. bodyTxL . referenceInputsTxBodyL))
                    rows = sectionOf "reference inputs" (viewLines run)
                length refs `shouldBe` 4
                take 1 rows
                    `shouldBe` ["  reference inputs: 4 (read, not spent)"]
                -- exactly one row for each of the four, each by its own
                -- identity, in the ledger's order
                length rows `shouldBe` 5
                concatMap (take 1 . words) (drop 1 rows) `shouldBe` refs
                forM_ refs $ \ref ->
                    filter (isPrefixOf ("    " <> ref <> " ")) (viewLines run)
                        `shouldSatisfy` ((== 1) . length)
        it
            "lists the collateral input, the total collateral and the collateral return"
            $ \run -> do
                row <- feeWalletRow
                row
                    `shouldSatisfy` isPrefixOf
                        "    862968f62cbf6a1da7745d71934609ef614dd9bc1184389cbb963cb4dff433b3#1 "
                sectionOf "collateral inputs" (viewLines run)
                    `shouldBe` ["  collateral inputs: 1", row]
                viewLines run `shouldContain` ["  total collateral: 2.171684 ADA"]
                sectionOf "collateral return" (viewLines run)
                    `shouldSatisfy` \case
                        [returned] -> isInfixOf " 399,986.143455 ADA" returned
                        _ -> False
        it "names the inputs the overlay names, and only those" $
            \run -> do
                let rows = drop 1 (sectionOf "inputs" (viewLines run))
                    named = filter (isInfixOf "(network_compliance treasury)") rows
                -- the fee wallet's input is at an address no entity declares
                length rows `shouldBe` 11
                length named `shouldBe` 10
                row <- feeWalletRow
                filter (isInfixOf "862968f6") rows `shouldBe` [row]
        it "lists 10 spend redeemers with their data and 1 reward redeemer" $
            \run -> do
                tx <- treasuryTransaction
                let spent = map txRef (Set.toAscList (tx ^. bodyTxL . inputsTxBodyL))
                    rows = sectionOf "redeemers" (viewLines run)
                    spends = filter (isPrefixOf "    spend ") rows
                    rewards = filter (isPrefixOf "    reward ") rows
                take 1 rows `shouldSatisfy` all (isPrefixOf "  redeemers: 11 ")
                length spends `shouldBe` 10
                length rewards `shouldBe` 1
                forM_ spends $ \row -> row `shouldSatisfy` isInfixOf "409100000000"
                -- every row is the structure of the redeemer the body carries
                let carried = tx ^. witsTxL . rdmrsTxWitsL
                    expected =
                        [ "    spend "
                            <> ref
                            <> " (network_compliance treasury): "
                            <> renderData (getPlutusData datum)
                            <> " (mem "
                            <> show mem
                            <> ", steps "
                            <> show steps
                            <> ")"
                        | (ConwaySpending (AsIx ix), (datum, ExUnits mem steps)) <-
                            Map.toAscList (unRedeemers carried)
                        , ref <- take 1 (drop (fromIntegral ix) spent)
                        ]
                length expected `shouldBe` 10
                forM_ expected $ \row -> rows `shouldContain` [row]
                let rewardData =
                        [ renderData (getPlutusData datum)
                            <> " (mem "
                            <> show mem
                            <> ", steps "
                            <> show steps
                            <> ")"
                        | (ConwayRewarding _, (datum, ExUnits mem steps)) <-
                            Map.toAscList (unRedeemers carried)
                        ]
                length rewardData `shouldBe` 1
                forM_ rewardData $ \rest ->
                    rows
                        `shouldContain` [ "    reward stake17xny6xu7rthlu4q9vq6dsjthqcd5t2fxj8hu9qhmaclup9q5msta3 (unnamed): "
                                            <> rest
                                        ]
                -- each spend redeemer points at an input of the transaction
                forM_ spends $ \row ->
                    filter
                        ( \ref ->
                            ("    spend " <> ref <> " (network_compliance treasury): ")
                                `isPrefixOf` row
                        )
                        spent
                        `shouldSatisfy` ((== 1) . length)
                rewards
                    `shouldSatisfy` all
                        ( isPrefixOf
                            "    reward stake17xny6xu7rthlu4q9vq6dsjthqcd5t2fxj8hu9qhmaclup9q5msta3 (unnamed): "
                        )
        it
            "says that redeemers are shown as carried and not checked against the script integrity hash"
            $ \run ->
                sectionOf "redeemers" (viewLines run)
                    `shouldSatisfy` \case
                        header : _ -> "not checked against the script integrity hash" `isInfixOf` header
                        [] -> False
        it
            "states a mismatch, and shows none of the metadata, when the metadata was altered after the body was built"
            $ \_ -> withTempDir "treasury" $ \dir -> do
                tx <- treasuryTransaction
                altered <-
                    treasuryBundleWith
                        (withCarriedAux [(1694, S "claimed-as-committed-9137")])
                let bundle = dir </> "altered.json"
                    committed = must "body hash" (bodyAuxHash tx)
                BS.writeFile bundle altered
                run <-
                    signViewRun (Just treasuryRulesDirectory) treasuryMagic bundle
                runExit run `shouldBe` ExitFailure 25
                let metadata = sectionOf "metadata" (lines (runErr run))
                length metadata `shouldBe` 1
                only metadata `shouldSatisfy` isInfixOf (hexOf committed)
                only metadata
                    `shouldSatisfy` (not . isInfixOf "committed by the body")
                runErr run
                    `shouldSatisfy` (not . isInfixOf "claimed-as-committed-9137")
                runErr run `shouldSatisfy` (not . isInfixOf "1694.body")
  where
    viewLines = lines . runErr
    txRef (TxIn (TxId h) (TxIx ix)) =
        hexOf (hashToBytes (extractHash h)) <> "#" <> show ix

{- | The sections the view of a transaction has, in the order it writes them.
| The references the decoded body makes: inputs, collateral and reference inputs.
-}
ownReferences :: ConwayTx -> [String]
ownReferences tx =
    map refOf . concat $
        [ Set.toAscList (body ^. inputsTxBodyL)
        , Set.toAscList (body ^. collateralInputsTxBodyL)
        , Set.toAscList (body ^. referenceInputsTxBodyL)
        ]
  where
    body = tx ^. bodyTxL

viewSections :: [String]
viewSections =
    [ "metadata"
    , "required signers"
    , "net flow by owner"
    , "valid from"
    , "valid until"
    , "inputs"
    , "collateral inputs"
    , "total collateral"
    , "collateral return"
    , "reference inputs"
    , "certificates"
    , "withdrawals"
    , "witness scripts"
    , "redeemers"
    ]
