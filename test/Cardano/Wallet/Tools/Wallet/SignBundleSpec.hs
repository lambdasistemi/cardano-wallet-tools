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
import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , BundleTransaction (..)
    , encodeBundle
    )
import Cardano.Wallet.Tools.Ledger.Envelope
    ( TextEnvelope (..)
    , decodeWitnessEnvelope
    , encodeTextEnvelope
    )
import Cardano.Wallet.Tools.Ledger.Witness (detachedWitness)
import Cardano.Wallet.Tools.Sign
    ( DetachedWitness (..)
    , encodeShelleyWitnessEnvelope
    )
import Control.Monad (forM, forM_)

import Data.ByteString qualified as BS
import Data.List (findIndex, isInfixOf, isPrefixOf)
import Data.List.NonEmpty (NonEmpty (..), toList)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text qualified as T
import Support.Ledger
import Support.Offline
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
            raw <- singularBundle
            let publicBundle = dir </> "public.json"
            BS.writeFile publicBundle (tamperJson (setMagic 764824073) raw)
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
                text `shouldSatisfy` isInfixOf ("fee " <> show fee <> " lovelace")
                forM_ outputs $ \(address, lovelace, assets) ->
                    text
                        `shouldSatisfy` isInfixOf
                            ( ": "
                                <> T.unpack address
                                <> " "
                                <> show lovelace
                                <> " lovelace, "
                                <> show assets
                                <> " asset"
                            )
                forM_ (btxEffects t) $ \effect ->
                    text
                        `shouldSatisfy` isInfixOf
                            ("builder claims: " <> T.unpack effect)
                forM_ others $ \u ->
                    text `shouldSatisfy` (not . isInfixOf (hexOf (btxIdentity u)))
            -- the view comes before the refusal that the passphrase caused
            lines err `shouldSatisfy` viewThenRefusal
    it
        "shows the true outputs of a bundle whose effects lie, and the effects only as the builder's claims"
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
                err `shouldSatisfy` isInfixOf (show lovelace <> " lovelace")
            -- the lie is shown, and only on a line that says it is a claim
            let claimLines = filter (isInfixOf lie') (lines err)
            claimLines `shouldSatisfy` (not . null)
            forM_ claimLines $ \l -> l `shouldSatisfy` isInfixOf "claim"
  where
    lie' = "pays 1 lovelace to addr_test1qlyingaddress"

signer :: Spec
signer = describe "which signer signed" $ do
    it "states the vault and no identity on standard error" $
        withStage $ \dir bundle vault -> do
            run <- cwtOn dir (signArgs bundle vault)
            runExit run `shouldBe` ExitSuccess
            runErr run
                `shouldSatisfy` isInfixOf ("cwt: signing with vault " <> vault <> ", no identity\n")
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
                    "cwt: signing with key file test/fixtures/bundle/singular-registry-create.skey\n"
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
