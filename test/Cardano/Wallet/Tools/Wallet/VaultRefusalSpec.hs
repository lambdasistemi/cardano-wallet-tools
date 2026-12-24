{- |
Module      : Cardano.Wallet.Tools.Wallet.VaultRefusalSpec
Description : What a vault that does not open says, and when
License     : Apache-2.0

Each case is a file made here, from a sound vault or by hand. A file
that is no vault, or one above the work factor limit, is refused before
a passphrase is asked for or read; after the passphrase each cause has
its own line. The intact file and its passphrase are the control. What
the other commands ask and print is the text the program wrote before
this change.
-}
module Cardano.Wallet.Tools.Wallet.VaultRefusalSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (Value, eitherDecodeStrict, encode, object, (.=))
import Data.Bits (xor)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BSL
import Data.List (isInfixOf)
import Support.BeforeSigning
import Support.Context
    ( PassRun (..)
    , Stage (..)
    , consumed
    , untouched
    )
import Support.Ledger (fixedKey, hexOf, keyHashBytes)
import Support.Offline
    ( otherPassphrase
    , secretText
    , skeyEnvelope
    )
import Support.Payment (payee)
import Support.RuleRuns (witnesses)
import Support.Send
    ( World (..)
    , ask
    , defaultHoldings
    , providerArguments
    , recipientText
    , runTreeTerminal
    , withWorld
    )
import Support.Terminal (Outcome (..))
import Support.Vault (encryptAtFactor)
import Support.Wallet (Run (..))
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import Test.Hspec

spec :: Spec
spec =
    describe
        "Cardano.Wallet.Tools.Wallet.VaultRefusal: a vault that does not open says why"
        $ do
            notAVault
            oneCauseEach
            otherCommands
            oneKeylessIdentity

-- * The files

sound :: IO ByteString
sound = encryptAtFactor 10 secretText (skeyEnvelope fixedKey)

-- | The lines of an age file up to and including its MAC, and the rest.
headerOf :: ByteString -> ([ByteString], ByteString)
headerOf = go []
  where
    go seen bytes =
        let (top, rest) = BC.break (== '\n') bytes
            beyond = BS.drop 1 rest
        in  if "---" `BS.isPrefixOf` top
                then (reverse (top : seen), beyond)
                else
                    if BS.null rest
                        then (reverse (top : seen), "")
                        else go (top : seen) beyond

assembled :: ([ByteString], ByteString) -> ByteString
assembled (header, payload) = BC.unlines header <> payload

-- | The file with the line at an index rewritten.
onLine
    :: Int -> (ByteString -> ByteString) -> ByteString -> ByteString
onLine n change bytes =
    let (header, payload) = headerOf bytes
    in  assembled
            ( [ if i == n then change l else l
              | (i, l) <- zip [0 ..] header
              ]
            , payload
            )

-- | Another base64 character in the place of the one at the offset.
otherCharacter :: Int -> ByteString -> ByteString
otherCharacter at l =
    let (kept, rest) = BS.splitAt at l
        swapped = case BC.uncons rest of
            Just ('A', more) -> BC.cons 'B' more
            Just (_, more) -> BC.cons 'A' more
            Nothing -> rest
    in  kept <> swapped

lastByteFlipped :: ByteString -> ByteString
lastByteFlipped bytes =
    case BS.unsnoc bytes of
        Just (kept, b) -> BS.snoc kept (b `xor` 1)
        Nothing -> bytes

atFactor :: String -> ByteString -> ByteString
atFactor n =
    onLine 1 $ \stanza ->
        BC.unwords (init (BC.words stanza) <> [BC.pack n])

publicKeyStanza :: [ByteString]
publicKeyStanza =
    [ "-> X25519 " <> BC.replicate 43 'A'
    , BC.replicate 43 'A'
    ]

-- | An age file sealed for a public key, which no passphrase opens.
forPublicKey :: ByteString
forPublicKey =
    assembled
        ( "age-encryption.org/v1"
            : publicKeyStanza
                <> ["--- " <> BC.replicate 43 'A']
        , BS.replicate 48 7
        )

-- | A passphrase stanza with another stanza beside it.
besideAnother :: ByteString -> ByteString
besideAnother bytes =
    let (header, payload) = headerOf bytes
        (stanzas, mac) = splitAt (length header - 1) header
    in  assembled (stanzas <> publicKeyStanza <> mac, payload)

armored :: ByteString
armored =
    "-----BEGIN AGE ENCRYPTED FILE-----\nYWdlLWVuY3J5cHRpb24ub3JnL3Yx\n-----END AGE ENCRYPTED FILE-----\n"

notVaults :: [(String, ByteString -> ByteString)]
notVaults =
    [ ("an empty file", const "")
    , ("a text", const "not an age file\n")
    , ("an armored age file", const armored)
    , ("an age file for a public key", const forPublicKey)
    , ("a header cut short", BS.take 40)
    , ("a passphrase stanza beside another", besideAnother)
    ]

notAVaultLine :: String
notAVaultLine =
    "not a vault: v.age does not have the header of an age file sealed with a passphrase"

aboveCapLine :: String
aboveCapLine =
    "cannot open the vault v.age: its scrypt work factor is 19, above the limit of 18"

wrongLine, damagedLine, noKeyLine :: String
wrongLine = "cannot open the vault v.age: the passphrase does not open it"
damagedLine =
    "cannot open the vault v.age: the passphrase is right and the file is damaged"
noKeyLine =
    "cannot open the vault v.age: it holds no payment signing key this program reads"

-- | A refusal of @sign@ names the cause and says no witness was written.
saidBySign :: String -> String
saidBySign l = "cwt: " <> l <> "; no witness written"

write :: Stage -> ByteString -> IO ()
write stage = BS.writeFile (stageDir stage </> "v.age")

refusedBySign :: Stage -> PassRun -> Expectation
refusedBySign stage run = do
    runExit (passRun run) `shouldBe` ExitFailure 25
    runOut (passRun run) `shouldBe` ""
    witnesses (stageDir stage) `shouldReturn` []

-- * Before a passphrase

notAVault :: Spec
notAVault = describe "not-a-vault-before-asking" $ do
    forM_ notVaults $ \(what, made) ->
        it ("refuses " <> what <> ", the passphrase unread") $
            withSignStage $ \stage -> do
                sound >>= write stage . made
                run <- signOnDescriptor stage "v.age" []
                refusedBySign stage run
                errLines' run `shouldBe` [saidBySign notAVaultLine]
                untouched run
    it "refuses a work factor above the limit, the passphrase unread" $
        withSignStage $ \stage -> do
            sound >>= write stage . atFactor "19"
            run <- signOnDescriptor stage "v.age" []
            refusedBySign stage run
            errLines' run `shouldBe` [saidBySign aboveCapLine]
            untouched run
    -- really sealed at the limit: slow, and one such vault is enough
    it "reads the passphrase and opens a vault sealed at the limit" $
        withSignStage $ \stage -> do
            encryptAtFactor 18 secretText (skeyEnvelope fixedKey)
                >>= write stage
            run <- signOnDescriptor stage "v.age" []
            runExit (passRun run) `shouldBe` ExitSuccess
            consumed run
    it "never asks a person at a terminal" $
        withSignStage $ \stage -> do
            write stage "not an age file\n"
            let said = saidBySign notAVaultLine
            -- the step: a run that asks instead shows what it asked
            outcome <- signOnTerminal stage "v.age" [] [(said, "")]
            (ranExit (outcomeResult outcome), ranOut (outcomeResult outcome))
                `shouldBe` (25, "")
            terminalLines (outcomeTerminal outcome)
                `shouldBe` [said]

errLines' :: PassRun -> [String]
errLines' = lines . runErr . passRun

-- * After the passphrase

damaged :: [(String, ByteString -> ByteString)]
damaged =
    [ ("a flipped byte of the header's MAC", onLine 3 (otherCharacter 4))
    , ("a flipped byte of the payload", lastByteFlipped)
    , ("a header with no payload", assembled . fmap (const "") . headerOf)
    ]

oneCauseEach :: Spec
oneCauseEach = describe "one-cause-each and no-witness-said" $ do
    it "opens the intact file with its passphrase" $
        withSignStage $ \stage -> do
            sound >>= write stage
            run <- signOnDescriptor stage "v.age" []
            runExit (passRun run) `shouldBe` ExitSuccess
    it "says a wrong passphrase does not open it" $
        withSignStage $ \stage -> do
            encryptAtFactor 10 otherPassphrase (skeyEnvelope fixedKey)
                >>= write stage
            run <- signOnDescriptor stage "v.age" []
            refusedBySign stage run
            last (errLines' run) `shouldBe` saidBySign wrongLine
    it "cannot tell a damaged passphrase stanza from a wrong passphrase" $
        withSignStage $ \stage -> do
            sound >>= write stage . onLine 2 (otherCharacter 0)
            run <- signOnDescriptor stage "v.age" []
            refusedBySign stage run
            last (errLines' run) `shouldBe` saidBySign wrongLine
    forM_ damaged $ \(what, made) ->
        it ("says the passphrase is right and the file damaged: " <> what) $
            withSignStage $ \stage -> do
                sound >>= write stage . made
                run <- signOnDescriptor stage "v.age" []
                refusedBySign stage run
                last (errLines' run) `shouldBe` saidBySign damagedLine
    forM_ damaged $ \(what, made) ->
        it ("does not call the passphrase right when it is wrong: " <> what) $
            withSignStage $ \stage -> do
                encryptAtFactor
                    10
                    otherPassphrase
                    (skeyEnvelope fixedKey)
                    >>= write stage . made
                run <- signOnDescriptor stage "v.age" []
                refusedBySign stage run
                last (errLines' run) `shouldBe` saidBySign wrongLine
    it "says a vault with a stake key holds no payment signing key" $
        withSignStage $ \stage -> do
            encryptAtFactor 10 secretText stakeKey >>= write stage
            run <- signOnDescriptor stage "v.age" []
            refusedBySign stage run
            last (errLines' run) `shouldBe` saidBySign noKeyLine
    it "says no witness written of an empty passphrase and a missing file" $
        withSignStage $ \stage -> do
            sound >>= write stage
            missing <- signOnDescriptor stage "nowhere.age" []
            refusedBySign stage missing
            errLines' missing
                `shouldBe` [saidBySign "cannot read the vault file: nowhere.age"]
            outcome <-
                signOnTerminal
                    stage
                    "v.age"
                    []
                    [("Enter its passphrase, or Ctrl-C to refuse: ", "\n")]
            (ranExit (outcomeResult outcome), ranOut (outcomeResult outcome))
                `shouldBe` (25, "")
            outcomeTerminal outcome
                `shouldSatisfy` isInfixOf "no witness written"
  where
    stakeKey =
        "{\"type\":\"StakeSigningKeyShelley_ed25519\",\"description\":\"\",\"cborHex\":\"5820"
            <> B16.encode stakeKeyBytes
            <> "\"}"

-- * The other commands

addressOfFixed :: String
addressOfFixed = "addr_test1vq6aahffs2sreuu70h8q8jpen98lmmpwc6cy788j6s8xrgc64xuck"

opening :: [(String, [String])]
opening =
    [ ("address", ["address", "--network-magic", "42"])
    , ("local-overlay", ["local-overlay", "--network-magic", "42"])
    , ("sign-tx", ["sign-tx"])
    ]

vaultArgs :: [String]
vaultArgs = ["--signing-key-vault", "v.age", "--passphrase-fd", "3"]

otherCommands :: Spec
otherCommands = describe "other-commands-kept" $ do
    sendCases
    forM_ opening $ \(command, args) ->
        it (command <> " says the same causes, without a word on witnesses") $
            withSignStage $ \stage -> do
                let said = do
                        run <- onDescriptor stage (args <> vaultArgs)
                        runOut (passRun run) `shouldBe` ""
                        pure (errLines' run, run)
                write stage "not an age file\n"
                (text, unread) <- said
                text `shouldBe` ["cwt: " <> notAVaultLine]
                untouched unread
                encryptAtFactor
                    10
                    otherPassphrase
                    (skeyEnvelope fixedKey)
                    >>= write stage
                (wrong, _) <- said
                wrong `shouldBe` ["cwt: " <> wrongLine]
                sound >>= write stage . lastByteFlipped
                (broken, _) <- said
                broken `shouldBe` ["cwt: " <> damagedLine]
    it "address asks and prints what it did" $
        withSignStage $ \stage -> do
            sound >>= write stage
            outcome <-
                cwtOnTerminal
                    stage
                    []
                    [ "address"
                    , "--signing-key-vault"
                    , "v.age"
                    , "--network-magic"
                    , "42"
                    ]
                    [("Vault passphrase: ", BC.unpack secretText <> "\n")]
            ranExit (outcomeResult outcome) `shouldBe` 0
            outcomeTerminal outcome `shouldBe` "Vault passphrase: \r\n"
            ranOut (outcomeResult outcome)
                `shouldBe` (addressOfFixed <> "\n")
    it "local-overlay asks and prints what it did" $
        withSignStage $ \stage -> do
            sound >>= write stage
            outcome <-
                cwtOnTerminal
                    stage
                    []
                    [ "local-overlay"
                    , "--signing-key-vault"
                    , "v.age"
                    , "--network-magic"
                    , "42"
                    ]
                    [("Vault passphrase: ", BC.unpack secretText <> "\n")]
            ranExit (outcomeResult outcome) `shouldBe` 0
            outcomeTerminal outcome `shouldBe` "Vault passphrase: \r\n"
            ranOut (outcomeResult outcome) `shouldBe` overlayOfFixed
    it "sign-tx asks and announces what it did" $
        withSignStage $ \stage -> do
            sound >>= write stage
            outcome <-
                cwtOnTerminal
                    stage
                    []
                    ["sign-tx", "--signing-key-vault", "v.age"]
                    [("Vault passphrase: ", BC.unpack secretText <> "\n")]
            (ranExit (outcomeResult outcome), ranOut (outcomeResult outcome))
                `shouldBe` (21, "")
            terminalLines (outcomeTerminal outcome)
                `shouldSatisfy` \case
                    [ "Vault passphrase: "
                        , "cwt: signing with vault v.age, no identity"
                        , refusal
                        ] ->
                            "cwt: cannot extract tx body: " `isInfixOf` refusal
                    _ -> False
    it "create asks twice and prints the address" $
        withSignStage $ \stage -> do
            outcome <-
                cwtOnTerminal
                    stage
                    []
                    [ "create"
                    , "--out"
                    , "new.age"
                    , "--network-magic"
                    , "42"
                    , "--work-factor"
                    , "10"
                    ]
                    chosen
            outcomeTerminal outcome `shouldBe` askedTwice
            let ran = outcomeResult outcome
            ranExit ran `shouldBe` 0
            case lines (ranOut ran) of
                [address] -> do
                    take 10 address `shouldBe` "addr_test1"
                    ranOut ran `shouldBe` (address <> "\n")
                other -> other `shouldSatisfy` ((== 1) . length)
    it "seal asks twice and prints nothing" $
        withSignStage $ \stage -> do
            BS.writeFile
                (stageDir stage </> "payment.skey")
                (skeyEnvelope fixedKey)
            outcome <-
                cwtOnTerminal
                    stage
                    []
                    [ "seal"
                    , "--signing-key"
                    , "payment.skey"
                    , "--out"
                    , "sealed.age"
                    , "--work-factor"
                    , "10"
                    ]
                    chosen
            outcomeTerminal outcome `shouldBe` askedTwice
            let ran = outcomeResult outcome
            (ranExit ran, ranOut ran) `shouldBe` (0, "")
  where
    -- the two prompts of the base, each answered
    chosen =
        [ ("New vault passphrase: ", BC.unpack secretText <> "\n")
        , ("Confirm vault passphrase: ", BC.unpack secretText <> "\n")
        ]
    askedTwice =
        "New vault passphrase: \r\nConfirm vault passphrase: \r\n"

overlayOfFixed :: String
overlayOfFixed =
    unlines
        [ "@prefix cardano: <https://lambdasistemi.github.io/cardano-ledger-rdf/vocab/cardano#> ."
        , "@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> ."
        , "@prefix : <urn:signer:overlay#> ."
        , ""
        , ":signer_payer a cardano:Entity ;"
        , "  rdfs:label \"signer.payer\" ;"
        , "  cardano:hasIdentifier _:signer_payer ."
        , ""
        , "_:signer_payer a cardano:Identifier ;"
        , "  cardano:leafType \"PaymentKey\" ;"
        , "  cardano:bytesHex \"35dedd2982a03cf39e7dce03c839994ffdec2ec6b04f1cf2d40e61a3\" ."
        , ""
        , ":signer_payer_address a cardano:Entity ;"
        , "  rdfs:label \"" <> addressOfFixed <> "\" ;"
        , "  cardano:hasIdentifier _:signer_payer_address ."
        , ""
        , "_:signer_payer_address a cardano:Identifier ;"
        , "  cardano:leafType \"PaymentKey\" ;"
        , "  cardano:bytesHex \"35dedd2982a03cf39e7dce03c839994ffdec2ec6b04f1cf2d40e61a3\" ."
        ]

{- | @send@ opens a vault too: its wallet's vault rewritten with the bytes
made from its passphrase, on a terminal. It refuses with the line for the
cause, sends nothing, and says nothing of a witness.
-}
sendRefuses
    :: (ByteString -> IO ByteString)
    -- ^ the vault, from the passphrase of the world
    -> Bool
    -- ^ whether the passphrase is asked for
    -> (FilePath -> String)
    -- ^ the cause, from the path of the vault
    -> Expectation
sendRefuses made asks cause =
    withWorld defaultHoldings id $ \world -> do
        let vault = worldVault world
            passphrase = BC.pack (worldPassphrase world)
            line = "cwt: " <> cause vault
            asked = "Vault passphrase: "
        made passphrase >>= BS.writeFile vault
        outcome <-
            onTerminal
                (takeDirectory (worldVault world))
                [ if asks
                    then (asked, worldPassphrase world <> "\n")
                    else (line, "")
                ]
                ( runTreeTerminal
                    world
                    []
                    ( [ "send"
                      , "--to"
                      , recipientText (ask payee 100000 [])
                      , "--signing-key-vault"
                      , vault
                      ]
                        <> providerArguments
                    )
                )
        let ((code, out), sent) = outcomeResult outcome
        (code, out, sent) `shouldBe` (ExitFailure 27, "", [])
        terminalLines (outcomeTerminal outcome)
            `shouldBe` ([asked | asks] <> [line])

sendCases :: Spec
sendCases = do
    it "send refuses a file that is no vault, the passphrase unread" $
        sendRefuses
            (\_ -> pure "not an age file\n")
            False
            ( \vault ->
                "not a vault: "
                    <> vault
                    <> " does not have the header of an age file sealed with a passphrase"
            )
    it "send says a wrong passphrase does not open it" $
        sendRefuses
            ( \_ ->
                encryptAtFactor
                    10
                    otherPassphrase
                    (skeyEnvelope fixedKey)
            )
            True
            ( \vault ->
                "cannot open the vault "
                    <> vault
                    <> ": the passphrase does not open it"
            )
    it "send says the passphrase is right and the payload damaged" $
        sendRefuses
            ( \passphrase ->
                lastByteFlipped
                    <$> encryptAtFactor 10 passphrase (skeyEnvelope fixedKey)
            )
            True
            ( \vault ->
                "cannot open the vault "
                    <> vault
                    <> ": the passphrase is right and the file is damaged"
            )

-- * One identity of several holds no key

-- | The sources an identity may have that yield no payment signing key.
keylessSources :: [(String, Value)]
keylessSources =
    [
        ( "a stake envelope"
        , cli
            [ "keyEnvelope"
                .= object
                    [ "type" .= ("StakeSigningKeyShelley_ed25519" :: String)
                    , "description" .= ("" :: String)
                    , "cborHex"
                        .= ("5820" <> hexOf stakeKeyBytes)
                    ]
            ]
        )
    , ("no envelope", cli [])
    ,
        ( "an unreadable address key"
        , address ["bech32" .= ("addr_xsk1notakey" :: String)]
        )
    , ("no address key", address [])
    ]
  where
    cli fields =
        object (("kind" .= ("cardano-cli-skey" :: String)) : fields)
    address fields =
        object
            ( ("kind" .= ("cardano-addresses-addr-xsk" :: String))
                : fields
            )

{- | The plaintext of a vault with the identity @alice@ of the source,
and @bob@ with a sound key when asked for.
-}
withKeyless :: Value -> Bool -> ByteString
withKeyless source andBob =
    BSL.toStrict . encode $
        object
            [ "cardanoTxSignVault"
                .= object
                    [ "version" .= (1 :: Int)
                    , "identities"
                        .= object
                            ( ("alice" .= identity "alice" source)
                                : ["bob" .= identity "bob" sound' | andBob]
                            )
                    ]
            ]
  where
    identity label of' =
        object
            [ "label" .= (label :: String)
            , "keyHash" .= hexOf (keyHashBytes fixedKey)
            , "source" .= of'
            ]
    sound' =
        object
            [ "kind" .= ("cardano-cli-skey" :: String)
            , "keyEnvelope"
                .= either
                    error
                    (id @Value)
                    (eitherDecodeStrict (skeyEnvelope fixedKey))
            ]

aliceHoldsNone :: String
aliceHoldsNone =
    "cwt: vault identity `alice` holds no payment signing key this program reads"

oneKeylessIdentity :: Spec
oneKeylessIdentity = describe "one-cause-each of the taken identity" $ do
    forM_ keylessSources $ \(what, source) -> do
        let said stage andBob extra = do
                encryptAtFactor 10 secretText (withKeyless source andBob)
                    >>= write stage
                onDescriptor
                    stage
                    ( ["address", "--network-magic", "42"]
                        <> vaultArgs
                        <> extra
                    )
            namesAlice run = do
                runOut (passRun run) `shouldBe` ""
                errLines' run `shouldBe` [aliceHoldsNone]
        it ("names the chosen identity with " <> what) $
            withSignStage $ \stage ->
                said stage True ["--vault-identity", "alice"]
                    >>= namesAlice
        it ("opens the other identity beside " <> what) $
            withSignStage $ \stage -> do
                run <- said stage True ["--vault-identity", "bob"]
                runOut (passRun run) `shouldBe` (addressOfFixed <> "\n")
        it ("names the only identity with " <> what) $
            withSignStage $ \stage ->
                said stage False [] >>= namesAlice
