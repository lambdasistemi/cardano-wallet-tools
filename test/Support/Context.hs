{- |
Module      : Support.Context
Description : A home with a wallet configuration and a context layer
License     : Apache-2.0

What the context specs run on, and what they compare against. Every run
is a process with a configuration home of its own. The identity of a
directory is computed here from its files, by the pipeline the rule set
package specification gives (the sha256 of a listing of sha256 digests),
never by the code under test.
-}
module Support.Context
    ( -- * A stage
      Stage (..)
    , withContextStage
    , cwtAt
    , cwtIn
    , contextAt
    , committedStage
    , commitByHand
    , appendConfig
    , checkAt
    , signArgs
    , keyedStage
    , boundByPermissions

      -- * Signing, and whether the passphrase was read
    , PassRun (..)
    , signAt
    , untouched
    , consumed

      -- * The oracle of an identity
    , identityOf'
    , listingOf
    , sha256Hex
    , filesOf

      -- * The layer, written by hand
    , PinEntry (..)
    , layerJson
    , writeLayer
    , readConfig
    , committedIn
    , baselinePath

      -- * Packages
    , namedPackage
    , treasuryPackageCopy
    , copyTree

      -- * The treasury bundle with a key of the test
    , bundleWithSigner
    , testKey
    , mainnetAddressOf

      -- * What a run said
    , line
    , errLines
    , outLines
    , contextRefusal
    ) where

import Control.Monad (forM, forM_, when)
import Crypto.Hash (SHA256 (..), hashWith)
import Data.Aeson
    ( Value (..)
    , eitherDecodeStrict
    , encode
    , object
    , (.=)
    )
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteArray qualified as BA
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BSL
import Data.List (isInfixOf, isPrefixOf, sortOn)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as Vector
import Data.Word (Word8)
import Support.Ledger
    ( fixedKey
    , runtimeKey
    , verKeyBytes
    )
import Support.Offline (expectedAddress, secretText, writeVaultOf)
import Support.RuleRuns (allKeep, writeBundle)
import Support.Rules
    ( RuleSpec (..)
    , noRules
    , paymentMinimumRule
    , writeRuleSet
    )
import Support.Vault (withTempDir)
import Support.Wallet (Run (..), childEnvironment)
import System.Directory
    ( copyFile
    , createDirectoryIfMissing
    , doesDirectoryExist
    , doesFileExist
    , findExecutable
    , listDirectory
    , makeAbsolute
    )
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.User (getEffectiveUserID)
import System.Process
    ( CreateProcess (..)
    , proc
    , readCreateProcessWithExitCode
    )
import Test.Hspec

import Cardano.Crypto.DSIGN (Ed25519DSIGN, SignKeyDSIGN)

-- | The directories of one run.
data Stage = Stage
    { stageDir :: FilePath
    -- ^ the working directory of every process
    , stageXdg :: FilePath
    -- ^ its @XDG_CONFIG_HOME@
    , stageConfigDir :: FilePath
    , stageConfig :: FilePath
    -- ^ the default wallet configuration file
    , stageLayer :: FilePath
    -- ^ the default layer directory
    }

{- | A case about permissions shows nothing to a user they do not bind, so
it fails there rather than passes.
-}
boundByPermissions :: Expectation
boundByPermissions = do
    user <- getEffectiveUserID
    when (user == 0) $
        expectationFailure
            "this case needs a user that permissions bind: run the suite as one"

-- | A temporary home with nothing in it.
withContextStage :: (Stage -> IO a) -> IO a
withContextStage action = withTempDir "context" $ \dir -> do
    let xdg = dir </> "xdg"
        cwtDir = xdg </> "cwt"
    createDirectoryIfMissing True (dir </> "home")
    action
        Stage
            { stageDir = dir
            , stageXdg = xdg
            , stageConfigDir = cwtDir
            , stageConfig = cwtDir </> "config.yaml"
            , stageLayer = cwtDir </> "context"
            }

environmentOf :: Stage -> [(String, String)] -> IO [(String, String)]
environmentOf stage added = do
    inherited <- getEnvironment
    let kept = filter (not . isPrefixOf "CWT_" . fst) inherited
    -- what a case adds takes the place of the stage's own
    pure . childEnvironment added $
        childEnvironment
            [ ("XDG_CONFIG_HOME", stageXdg stage)
            , ("HOME", stageDir stage </> "home")
            ]
            kept

cwtPath :: IO FilePath
cwtPath =
    findExecutable "cwt" >>= maybe (fail "cwt is not on the path") pure

-- | @cwt@ on the stage, with variables added.
cwtAt :: Stage -> [(String, String)] -> [String] -> IO Run
cwtAt stage added args = cwtIn stage added args ""

-- | @cwt@ on the stage, with standard input.
cwtIn :: Stage -> [(String, String)] -> [String] -> String -> IO Run
cwtIn stage added args input = do
    exe <- cwtPath
    environment <- environmentOf stage added
    (code, out, err) <-
        readCreateProcessWithExitCode
            (proc exe args)
                { env = Just environment
                , cwd = Just (stageDir stage)
                , new_session = True
                }
            input
    pure (Run code out err)

-- | @cwt context@ with the arguments given.
contextAt :: Stage -> [String] -> IO Run
contextAt stage args = cwtAt stage [] ("context" : args)

-- | A run of @sign@ and what it left on the passphrase descriptor.
data PassRun = PassRun
    { passRun :: Run
    , passLeft :: ByteString
    -- ^ what was still to be read from descriptor 3 when @cwt@ ended
    }

-- | The bytes put on descriptor 3.
passphraseBytes :: ByteString
passphraseBytes = secretText <> "\n"

{- | @cwt@ with the passphrase file open as descriptor 3, and what nobody
read from it afterwards.
-}
signAt :: Stage -> [(String, String)] -> [String] -> IO PassRun
signAt stage added args = do
    exe <- cwtPath
    let secret = stageDir stage </> "passphrase"
        left = stageDir stage </> "left"
    BS.writeFile secret passphraseBytes
    environment <-
        environmentOf
            stage
            (("SPEC_SECRET", secret) : ("SPEC_LEFT", left) : added)
    (code, out, err) <-
        readCreateProcessWithExitCode
            ( proc
                "sh"
                ( [ "-c"
                  , "exec 3<\"$SPEC_SECRET\"; \"$0\" \"$@\"; status=$?; cat <&3 > \"$SPEC_LEFT\"; exit $status"
                  , exe
                  ]
                    <> args
                )
            )
                { env = Just environment
                , cwd = Just (stageDir stage)
                , new_session = True
                }
            ""
    PassRun (Run code out err) <$> BS.readFile left

-- | Nothing was read from the passphrase descriptor.
untouched :: PassRun -> Expectation
untouched run = passLeft run `shouldBe` passphraseBytes

-- | The passphrase was read: the control of 'untouched'.
consumed :: PassRun -> Expectation
consumed run = passLeft run `shouldNotBe` passphraseBytes

-- | The sha256 of the bytes, as lowercase hex.
sha256Hex :: ByteString -> String
sha256Hex = BC.unpack . B16.encode . BA.convert . hashWith SHA256

-- | Every regular file below a directory, as path and bytes.
filesOf :: FilePath -> IO [(FilePath, ByteString)]
filesOf root = go ""
  where
    go relative = do
        names <- listDirectory (root </> relative)
        fmap concat . forM names $ \name -> do
            let path = if null relative then name else relative <> "/" <> name
            isDirectory <- doesDirectoryExist (root </> path)
            if isDirectory
                then go path
                else do
                    bytes <- BS.readFile (root </> path)
                    pure [(path, bytes)]

{- | The listing of a directory: one line per file, the sha256 of its
bytes, two spaces, its path, the lines in the order of the UTF-8 bytes of
the paths.
-}
listingOf :: FilePath -> IO ByteString
listingOf root = do
    files <- filesOf root
    pure . BS.concat $
        [ BC.pack (sha256Hex bytes)
            <> "  "
            <> TE.encodeUtf8 (T.pack path)
            <> "\n"
        | (path, bytes) <- sortOn (TE.encodeUtf8 . T.pack . fst) files
        ]

-- | The identity of a directory, computed by the test.
identityOf' :: FilePath -> IO String
identityOf' root = ("sha256:" <>) . sha256Hex <$> listingOf root

-- | A pin as the layer file writes it.
data PinEntry = PinEntry
    { pinName :: String
    , pinIdentity :: String
    , pinDirectory :: FilePath
    }
    deriving stock (Show)

-- | The text of @context.json@.
layerJson :: [PinEntry] -> [Value] -> BSL.ByteString
layerJson pins vaults =
    encode $
        object
            [ "format" .= (1 :: Int)
            , "packages"
                .= [ object
                    [ "name" .= pinName p
                    , "identity" .= pinIdentity p
                    , "directory" .= pinDirectory p
                    ]
                   | p <- pins
                   ]
            , "vaults" .= vaults
            ]

-- | Write a layer by hand: the pins and the own keys file.
writeLayer :: FilePath -> [PinEntry] -> String -> IO ()
writeLayer dir pins self = do
    createDirectoryIfMissing True dir
    BSL.writeFile (dir </> "context.json") (layerJson pins [])
    writeFile (dir </> "self.ttl") self

{- | A stage with the layer of the pins and own keys written by hand and
committed by @cwt context commit@.
-}
committedStage :: [PinEntry] -> String -> (Stage -> IO a) -> IO a
committedStage pins self action = withContextStage $ \stage -> do
    writeLayer (stageLayer stage) pins self
    run <- contextAt stage ["commit"]
    (runExit run, runErr run) `shouldBe` (ExitSuccess, "")
    action stage

{- | Commit the layer in the default place without the program: the
baseline and the @context-identity@ line, from the test's own listing.
-}
commitByHand :: Stage -> FilePath -> IO String
commitByHand stage layer = do
    identity <- identityOf' layer
    listing <- listingOf layer
    createDirectoryIfMissing
        True
        (stageConfigDir stage </> "context-baseline")
    BS.writeFile (baselinePath stage identity) listing
    appendConfig stage ("context-identity: " <> identity)
    pure identity

-- | A line added to the default configuration file.
appendConfig :: Stage -> String -> IO ()
appendConfig stage text = do
    createDirectoryIfMissing True (stageConfigDir stage)
    appendFile (stageConfig stage) (text <> "\n")

-- | @cwt bundle check@ of the stage's bundle.
checkAt :: Stage -> [(String, String)] -> [String] -> IO Run
checkAt stage environment extra =
    cwtAt stage environment (["bundle", "check", "bundle.json"] <> extra)

-- | @sign@ of the stage's bundle with the vault of the name.
signArgs :: String -> [String] -> [String]
signArgs vault extra =
    [ "sign"
    , "bundle.json"
    , "--signing-key-vault"
    , vault
    , "--passphrase-fd"
    , "3"
    ]
        <> extra

{- | A stage with a bundle of transactions that keep the payment rule and
a vault of its signer, and no layer.
-}
keyedStage :: (Stage -> IO a) -> IO a
keyedStage action = withContextStage $ \stage -> do
    writeBundle (stageDir stage) allKeep
    writeVaultOf (stageDir stage </> "fixed.age") fixedKey
    action stage

-- | The configuration file, when it is there.
readConfig :: Stage -> IO (Maybe ByteString)
readConfig stage = do
    there <- doesFileExist (stageConfig stage)
    if there
        then Just <$> BS.readFile (stageConfig stage)
        else pure Nothing

-- | The identity a configuration file commits, from its top-level line.
committedIn :: ByteString -> Maybe String
committedIn bytes =
    case [ drop (length key) l
         | l <- lines (BC.unpack bytes)
         , key `isPrefixOf` l
         ] of
        [value] -> Just (takeWhile (`notElem` (" \r\"'" :: String)) value)
        _ -> Nothing
  where
    key = "context-identity: "

-- | Where the baseline of an identity lives beside the default file.
baselinePath :: Stage -> String -> FilePath
baselinePath stage identity =
    stageConfigDir stage
        </> "context-baseline"
        </> drop (length ("sha256:" :: String)) identity

{- | A rule set package with a name of its own, whose one rule refuses a
payment below a minimum: the directory and the identity the test computes.
-}
namedPackage :: FilePath -> String -> IO PinEntry
namedPackage dir name = do
    let root = dir </> name
    _ <-
        writeRuleSet
            root
            noRules
                { specShapes = [paymentMinimumRule]
                }
    manifest <- BS.readFile (root </> "rule-set.json")
    BS.writeFile (root </> "rule-set.json") (renamed manifest)
    identity <- identityOf' root
    pure (PinEntry name identity root)
  where
    renamed bytes = case eitherDecodeStrict bytes of
        Right (Object o) ->
            BSL.toStrict . encode . Object $
                KeyMap.insert "name" (String (T.pack name)) o
        _ -> error "Support.Context: the manifest is not an object"

-- | A copy of the treasury package of the signer view fixtures.
treasuryPackageCopy :: FilePath -> IO PinEntry
treasuryPackageCopy target = do
    source <- makeAbsolute "test/fixtures/signer-view/internal-movement"
    copyTree source target
    identity <- identityOf' target
    pure (PinEntry "amaru-treasury-internal-movement" identity target)

-- | A copy of a directory of regular files.
copyTree :: FilePath -> FilePath -> IO ()
copyTree from to = do
    createDirectoryIfMissing True to
    names <- listDirectory from
    forM_ names $ \name -> do
        isDirectory <- doesDirectoryExist (from </> name)
        if isDirectory
            then copyTree (from </> name) (to </> name)
            else copyFile (from </> name) (to </> name)

-- | A key generated by the test: distinct for each byte.
testKey :: Word8 -> SignKeyDSIGN Ed25519DSIGN
testKey = runtimeKey

-- | The enterprise address of a key on mainnet.
mainnetAddressOf :: SignKeyDSIGN Ed25519DSIGN -> String
mainnetAddressOf = T.unpack . expectedAddress 764824073 . verKeyBytes

{- | A copy of the treasury bundle with the addresses added to its signers,
written in the directory.
-}
bundleWithSigner :: FilePath -> [String] -> IO FilePath
bundleWithSigner dir addresses = do
    source <- BS.readFile "test/fixtures/signer-view/treasury-bundle.json"
    let target = dir </> "bundle.json"
    case eitherDecodeStrict source of
        Right (Object o)
            | Just (Array signers) <- KeyMap.lookup "signers" o -> do
                let added =
                        signers
                            <> Vector.fromList (map (String . T.pack) addresses)
                BSL.writeFile target . encode . Object $
                    KeyMap.insert "signers" (Array added) o
                pure target
        _ -> fail "the treasury bundle is not a bundle"

-- | Whether a line of the text is exactly this one.
line :: String -> String -> Expectation
line wanted text = lines text `shouldSatisfy` elem wanted

errLines, outLines :: Run -> [String]
errLines = lines . runErr
outLines = lines . runOut

{- | A refusal of a @cwt context@ command: status 29, one line on standard
error carrying every piece.
-}
contextRefusal :: Run -> [String] -> Expectation
contextRefusal run pieces = do
    (runExit run, runOut run) `shouldBe` (ExitFailure 29, "")
    length (errLines run) `shouldBe` 1
    forM_ pieces $ \piece ->
        runErr run `shouldSatisfy` isInfixOf piece
