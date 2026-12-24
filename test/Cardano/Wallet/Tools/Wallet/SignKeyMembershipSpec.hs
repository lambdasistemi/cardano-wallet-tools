{- |
Module      : Cardano.Wallet.Tools.Wallet.SignKeyMembershipSpec
Description : sign compares the opened key with the bundle's signers before it signs
License     : Apache-2.0

A key that is not among the bundle's signers is refused as soon as it is
opened: before anything is announced, before a signature is computed,
naming the address of the key on the bundle's network and its key hash.
The address expected is the one @cwt address@ prints for the same key, run
on the bundle's magic, never typed here. That no signature is computed is
observed by running the sign path with a signer that counts its calls.
-}
module Cardano.Wallet.Tools.Wallet.SignKeyMembershipSpec (spec) where

import Cardano.Wallet.Tools.Ledger.Bundle
    ( Bundle (..)
    , decodeBundle
    , encodeBundle
    , renderBundleRefusal
    )
import Cardano.Wallet.Tools.Ledger.SignBundle
    ( SignRefusal (..)
    , bundleWitnesses
    )
import Cardano.Wallet.Tools.Sign (Signer (..))
import Cardano.Wallet.Tools.Vault.Payload
    ( OpenedKey (..)
    , parseSigningKeyEnvelope
    , signerFromKey
    )
import Cardano.Wallet.Tools.Wallet.Command.Sign
    ( SignOptions (..)
    , runSignWith
    )
import Cardano.Wallet.Tools.Wallet.Context (ContextSettings (..))
import Cardano.Wallet.Tools.Wallet.Settings (SignerSource (..))
import Control.Monad (forM, forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (findIndex, isInfixOf, isPrefixOf, sort)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Word (Word32)
import Support.Ledger
import Support.LocalOverlay
    ( applicationPackage
    , localArg
    , overlayCommand
    , payerOverlay
    , payerRefusal
    , writeLocal
    )
import Support.NetworkGuard (versionOne)
import Support.Offline
import Support.RuleRuns (signWith, withStage, witnesses)
import Support.Rules (atScript, noDatum)
import Support.Vault (withTempDir)
import Support.Wallet
import System.Directory (doesDirectoryExist, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

-- | The plaintext key file of the key the Singular bundle lists.
listedKeyFile :: FilePath
listedKeyFile = "test/fixtures/bundle/singular-registry-create.skey"

{- | The way a key is given to @sign@: a vault, or a plaintext key file.
The listed key and the key that is not listed, each by that way.
-}
data Way = Way
    { wayName :: String
    , wayListed :: FilePath -> [String]
    , wayStranger :: FilePath -> [String]
    }

ways :: [Way]
ways =
    [ Way
        "vault"
        ( \dir ->
            ["--signing-key-vault", dir </> "listed.age", "--passphrase-fd", "3"]
        )
        ( \dir ->
            [ "--signing-key-vault"
            , dir </> "stranger.age"
            , "--passphrase-fd"
            , "3"
            ]
        )
    , Way
        "key file"
        (const ["--signing-key", listedKeyFile])
        (\dir -> ["--signing-key", dir </> "stranger.skey"])
    ]

{- | A directory with the bundle of Singular, the vault and the key file
of the key it lists, the vault and the key file of a key it does not
list, and the passphrase file of the vaults.
-}
withMembershipStage :: (FilePath -> IO a) -> IO a
withMembershipStage action = withTempDir "membership" $ \dir -> do
    singularBundle >>= BS.writeFile (dir </> "bundle.json")
    singularKey >>= writeVaultFrom (dir </> "listed.age") secretText
    writeVaultOf (dir </> "stranger.age") strangerKey
    BS.writeFile (dir </> "stranger.skey") (skeyEnvelope strangerKey)
    _ <- passphraseFile dir secretText
    action dir

-- | @cwt sign@ on the stage's bundle, the passphrase file as descriptor 3.
signOn :: FilePath -> [String] -> IO Run
signOn dir signerArgs =
    cwtWith
        []
        (dir </> "passphrase")
        (["sign", dir </> "bundle.json"] <> signerArgs)

-- | Every file under the directory with its bytes, a directory by its name.
snapshot :: FilePath -> IO [(FilePath, ByteString)]
snapshot dir = do
    names <- sort <$> listDirectory dir
    concat
        <$> forM
            names
            ( \name -> do
                isDirectory <- doesDirectoryExist (dir </> name)
                if isDirectory
                    then do
                        inside <- snapshot (dir </> name)
                        pure [(name <> "/" <> n, b) | (n, b) <- inside]
                    else (\b -> [(name, b)]) <$> BS.readFile (dir </> name)
            )

-- | The network magic the Singular bundle records.
singularMagic :: IO Word32
singularMagic =
    singularBundle
        >>= either (fail . renderBundleRefusal) (pure . bundleNetworkMagic)
            . decodeBundle

{- | The address of the key file on the bundle's network, as @cwt address@
prints it for that key: asked of the program, not spelled here.
-}
addressOfKeyFile :: FilePath -> FilePath -> Word32 -> IO String
addressOfKeyFile dir keyFile network = do
    run <-
        cwtWith
            []
            (dir </> "passphrase")
            (["address", "--signing-key", keyFile] <> magicArgs network)
    runExit run `shouldBe` ExitSuccess
    let address = T.unpack (T.strip (T.pack (runOut run)))
    address
        `shouldSatisfy` isPrefixOf
            (if network == 764824073 then "addr1" else "addr_test1")
    pure address

-- | What a refusal of an unlisted key says, all on one line.
refusalWords :: String -> [String]
refusalWords address =
    [ "cwt: No matching signer. No witness written."
    , address
    , hexOf (keyHashBytes strangerKey)
    , "is not among the bundle's signers"
    ]

-- | The lines of standard error that say all the words of the refusal.
refusalLines :: String -> Run -> [String]
refusalLines address run =
    [ l
    | l <- lines (runErr run)
    , all (`isInfixOf` l) (refusalWords address)
    ]

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.SignKeyMembership: the opened key is compared with the signers before anything is signed"
        $ do
            unlisted
            listed
            noSignature
            wholeBundle
            mainnet
            ownOverlay
            behindOverlayCheck
            finalCheck
            documented

unlisted :: Spec
unlisted = describe "a key the bundle does not list" $
    forM_ ways $ \way -> do
        it
            ( "from a "
                <> wayName way
                <> " is refused naming its address and key hash, with no witness written, before signing is announced"
            )
            $ withMembershipStage
            $ \dir -> do
                network <- singularMagic
                address <- addressOfKeyFile dir (dir </> "stranger.skey") network
                untouched <- snapshot dir
                run <- signOn dir (wayStranger way dir)
                runExit run `shouldBe` ExitFailure 25
                runOut run `shouldBe` ""
                length (refusalLines address run) `shouldBe` 1
                -- a vault is opened after the view; a key file is read and
                -- refused before it. Nothing is announced either way
                isInfixOf "transaction 1 of 2" (runErr run)
                    `shouldBe` (wayName way == "vault")
                runErr run `shouldSatisfy` (not . isInfixOf "signing with")
                snapshot dir `shouldReturn` untouched

listed :: Spec
listed = describe "a key the bundle lists" $
    forM_ ways $ \way ->
        it
            ( "from a "
                <> wayName way
                <> " shows the view, announces the signer, and writes one verifying witness per transaction"
            )
            $ withMembershipStage
            $ \dir -> do
                txs <- singularBundle >>= bundleTransactions'
                length txs `shouldBe` 2
                run <- signOn dir (wayListed way dir)
                runExit run `shouldBe` ExitSuccess
                lines (runOut run)
                    `shouldBe` [dir </> hexOf (btxIdentity t) <> ".witness" | t <- txs]
                let err = lines (runErr run)
                    viewAt = findIndex (isInfixOf "transaction 1 of 2") err
                    announcedAt = findIndex (isInfixOf "signing with") err
                viewAt `shouldSatisfy` (/= Nothing)
                announcedAt `shouldSatisfy` (/= Nothing)
                viewAt `shouldSatisfy` (< announcedAt)
                forM_ txs $ \t -> do
                    Right witness <-
                        readWitnessFile (dir </> hexOf (btxIdentity t) <> ".witness")
                    witnessVerifies (btxTx t) witness `shouldBe` True
                    witnessVerifies (btxTx t) (flipped witness) `shouldBe` False

noSignature :: Spec
noSignature =
    describe "the signing step, run with a signer that counts its calls" $ do
        it "is never reached for a key the bundle does not list" $
            withMembershipStage $ \dir -> do
                calls <- newIORef (0 :: Int)
                untouched <- snapshot dir
                result <-
                    runSignWith
                        (counting calls)
                        "cwt"
                        []
                        (optionsOf dir (dir </> "stranger.skey"))
                result `shouldSatisfy` isLeft'
                readIORef calls `shouldReturn` 0
                snapshot dir `shouldReturn` untouched
        it "is reached once per transaction for a key the bundle lists" $
            withMembershipStage $ \dir -> do
                calls <- newIORef (0 :: Int)
                result <-
                    runSignWith
                        (counting calls)
                        "cwt"
                        []
                        (optionsOf dir listedKeyFile)
                fmap length result `shouldBe` Right 2
                readIORef calls `shouldReturn` 2
  where
    counting calls key =
        let signer = signerFromKey key
        in  Signer $ \body ->
                modifyIORef' calls (+ 1) >> signTxBody signer body
    optionsOf dir keyFile =
        SignOptions
            { signBundlePath = dir </> "bundle.json"
            , signWitnessDirectory = Nothing
            , signSigner = SignerKeyFile keyFile
            , signNetworkMagic = Nothing
            , signRules = Nothing
            , signLocalOverlay = Nothing
            , signContext =
                ContextSettings
                    { contextNamed = Nothing
                    , contextDefault = dir </> "context"
                    , contextCommitted = Nothing
                    , contextConfigFile = dir </> "config.yaml"
                    }
            }
    isLeft' = either (const True) (const False)

wholeBundle :: Spec
wholeBundle = describe "a bundle of two transactions that no body names a key for" $ do
    it
        "a listed key signs both transactions, though neither body requires it"
        $ withChained
        $ \dir txs -> do
            length txs `shouldBe` 2
            -- the premise: no body names the key as a required signer
            forM_ txs $ \tx -> requiredOf tx `shouldSatisfy` Set.null
            run <-
                signOn
                    dir
                    ["--signing-key-vault", dir </> "fixed.age", "--passphrase-fd", "3"]
            runExit run `shouldBe` ExitSuccess
            length (lines (runOut run)) `shouldBe` 2
            forM_ txs $ \tx -> do
                Right witness <-
                    readWitnessFile (dir </> hexOf (identityOf tx) <> ".witness")
                witnessVerifies tx witness `shouldBe` True
    it
        "an unlisted key signs neither transaction and no file is written for either"
        $ withChained
        $ \dir _ -> do
            untouched <- snapshot dir
            run <-
                signOn
                    dir
                    [ "--signing-key-vault"
                    , dir </> "stranger.age"
                    , "--passphrase-fd"
                    , "3"
                    ]
            runExit run `shouldBe` ExitFailure 25
            runOut run `shouldBe` ""
            runErr run `shouldSatisfy` isInfixOf "No witness written."
            witnesses dir `shouldReturn` []
            snapshot dir `shouldReturn` untouched
  where
    withChained action = withTempDir "membership" $ \dir -> do
        let txs = chainedBodies 5000
        BS.writeFile (dir </> "bundle.json") (encodeBundle (bundleOf txs))
        writeVaultOf (dir </> "fixed.age") fixedKey
        writeVaultOf (dir </> "stranger.age") strangerKey
        _ <- passphraseFile dir secretText
        action dir txs

ownOverlay :: Spec
ownOverlay = describe
    "a key the bundle does not list, with the overlay written for that key"
    $ forM_ ways
    $ \way ->
        it
            ( "from a "
                <> wayName way
                <> " is refused for the key's membership, not for its overlay"
            )
            $ withStage [atScript 1 noDatum]
            $ \dir -> do
                BS.writeFile (dir </> "stranger.skey") (skeyEnvelope strangerKey)
                writeVaultOf (dir </> "stranger.age") strangerKey
                rules <- applicationPackage dir
                written <-
                    overlayCommand
                        dir
                        (["--signing-key", dir </> "stranger.skey"] <> magicArgs 42)
                runExit written `shouldBe` ExitSuccess
                -- the overlay names the same key that signs
                runOut written
                    `shouldSatisfy` isInfixOf (hexOf (keyHashBytes strangerKey))
                local <- writeLocal dir "local.ttl" (runOut written)
                address <- addressOfKeyFile dir (dir </> "stranger.skey") 42
                untouched <- snapshot dir
                run <-
                    signWith
                        [("CWT_RULES", rules)]
                        dir
                        (wayStranger way dir)
                        (localArg local)
                runExit run `shouldBe` ExitFailure 25
                runOut run `shouldBe` ""
                length (refusalLines address run) `shouldBe` 1
                runErr run `shouldSatisfy` (not . isInfixOf "signing with")
                runErr run `shouldSatisfy` (not . isInfixOf payerRefusal)
                witnesses dir `shouldReturn` []
                snapshot dir `shouldReturn` untouched

finalCheck :: Spec
finalCheck = describe "the check on the witnesses of the bundle" $ do
    it
        "still refuses by itself when it is handed a signer that is not listed"
        $ do
            bundle <- singularBundleDecoded
            key <- openedOf (skeyEnvelope strangerKey)
            result <- bundleWitnesses (signerFromKey key) bundle
            case result of
                Left SignKeyNotASigner{} -> pure ()
                other ->
                    expectationFailure
                        ("expected a refusal, got " <> show (fmap length other))
    it "gives a witness per transaction to a signer that is listed" $ do
        bundle <- singularBundleDecoded
        key <- singularKey >>= openedOf
        result <- bundleWitnesses (signerFromKey key) bundle
        fmap length result `shouldBe` Right 2
  where
    singularBundleDecoded =
        singularBundle
            >>= either (fail . renderBundleRefusal) pure . decodeBundle
    openedOf envelope =
        either
            (const (fail "not a signing key"))
            (pure . OpenedPlain)
            (parseSigningKeyEnvelope envelope)

documented :: Spec
documented = describe "the documentation of signing a bundle" $ do
    it
        "quotes the refusal of a key the bundle does not list as the program prints it, and says the key is compared right after it is opened"
        $ withMembershipStage
        $ \dir -> do
            page <- T.pack <$> readFile "docs/bundle.md"
            let section =
                    fst . T.breakOn "\n## " . T.drop 1 . snd $
                        T.breakOn "\n## Signing a bundle" page
            run <-
                signOn
                    dir
                    ["--signing-key", "test/fixtures/vault/payment.skey"]
            runExit run `shouldBe` ExitFailure 25
            let printed =
                    [ l | l <- lines (runErr run), "is not among the bundle's signers" `isInfixOf` l
                    ]
            length printed `shouldBe` 1
            -- the line is quoted whole, in the section on signing a bundle
            forM_ printed $ \line ->
                section `shouldSatisfy` T.isInfixOf (T.pack line)
            T.unwords (T.words section)
                `shouldSatisfy` T.isInfixOf
                    "signers right after it is opened, before the signer is announced and before anything is signed"

mainnet :: Spec
mainnet = describe "a bundle of the main network" $
    forM_ ways $ \way ->
        it
            ( "refuses a key it does not list from a "
                <> wayName way
                <> ", naming its address on that network"
            )
            $ withTempDir "membership"
            $ \dir -> do
                -- a bundle every address of which is on mainnet, the fixed key its signer
                BS.writeFile
                    (dir </> "bundle.json")
                    (encodeBundle (fst (versionOne 764824073 [])))
                writeVaultOf (dir </> "stranger.age") strangerKey
                BS.writeFile (dir </> "stranger.skey") (skeyEnvelope strangerKey)
                _ <- passphraseFile dir secretText
                address <- addressOfKeyFile dir (dir </> "stranger.skey") 764824073
                onTestnet <- addressOfKeyFile dir (dir </> "stranger.skey") 42
                -- the two spellings of the key differ, so the line can tell them apart
                address `shouldNotBe` onTestnet
                run <- signOn dir (wayStranger way dir)
                runExit run `shouldBe` ExitFailure 25
                runOut run `shouldBe` ""
                length (refusalLines address run) `shouldBe` 1
                runErr run `shouldSatisfy` (not . isInfixOf onTestnet)
                runErr run `shouldSatisfy` (not . isInfixOf "signing with")
                witnesses dir `shouldReturn` []

behindOverlayCheck :: Spec
behindOverlayCheck = describe
    "a key the bundle does not list, with the overlay of another key"
    $ forM_ ways
    $ \way ->
        it
            ( "from a "
                <> wayName way
                <> " is refused for its membership, ahead of the payer of the overlay"
            )
            $ withStage [atScript 1 noDatum]
            $ \dir -> do
                _ <- passphraseFile dir secretText
                BS.writeFile (dir </> "stranger.skey") (skeyEnvelope strangerKey)
                writeVaultOf (dir </> "stranger.age") strangerKey
                rules <- applicationPackage dir
                -- a well-formed overlay whose payer is the key the bundle lists
                local <-
                    writeLocal dir "local.ttl" $
                        payerOverlay
                            (keyHashBytes fixedKey)
                            (addressText (addressOf fixedKey))
                address <- addressOfKeyFile dir (dir </> "stranger.skey") 42
                untouched <- snapshot dir
                run <-
                    signWith
                        [("CWT_RULES", rules)]
                        dir
                        (wayStranger way dir)
                        (localArg local)
                runExit run `shouldBe` ExitFailure 25
                runOut run `shouldBe` ""
                length (refusalLines address run) `shouldBe` 1
                runErr run `shouldSatisfy` (not . isInfixOf payerRefusal)
                runErr run `shouldSatisfy` (not . isInfixOf "signing with")
                witnesses dir `shouldReturn` []
                snapshot dir `shouldReturn` untouched
