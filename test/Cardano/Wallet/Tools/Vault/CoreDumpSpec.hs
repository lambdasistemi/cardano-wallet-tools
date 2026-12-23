{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE CPP #-}

{- |
Module      : Cardano.Wallet.Tools.Vault.CoreDumpSpec
Description : A process that takes a passphrase leaves no core dump
License     : Apache-2.0

The two settings are read back from inside the process that made them.
Each example first puts the process back where it dumps, and requires
that it does, so that a setting found in force was made by the code
under test. Nothing here is crashed: that the kernel then writes no dump
is shown in the virtual machine of @nix\/no-core-dump.nix@.
-}
module Cardano.Wallet.Tools.Vault.CoreDumpSpec (spec) where

import Cardano.Wallet.Tools.Vault.CoreDump
    ( forbidCoreDumps
    , forbidCoreDumpsWith
    )
import Cardano.Wallet.Tools.Vault.Passphrase
    ( Confirmation (..)
    , PassphraseSource (..)
    , mkPassphrase
    , readPassphrase
    , readTerminalPassphrase
    )
import Cardano.Wallet.Tools.Wallet.Passphrase
    ( PassphraseChoice (..)
    , passphraseSourceFor
    , readPassphraseFrom
    )
import Cardano.Wallet.Tools.Wallet.Settings (SignerSource (..))
import Cardano.Wallet.Tools.Wallet.Signer (openSigner, resolveSigner)
import Control.Concurrent
    ( forkIO
    , newEmptyMVar
    , putMVar
    , takeMVar
    , threadDelay
    )
import Control.Exception (bracket)
import Control.Monad (void, when)
import Data.ByteString.Char8 qualified as BC
import Data.IORef
    ( modifyIORef'
    , newIORef
    , readIORef
    )
import Data.Text qualified as T
import Support.Terminal (Outcome (..), onTerminal)
import System.Exit (ExitCode (..))
import System.IO
    ( BufferMode (NoBuffering)
    , hClose
    , hFlush
    , hPutStr
    , hSetBuffering
    )
import System.Posix.IO (closeFd, createPipe, fdToHandle)
import System.Posix.Resource
    ( Resource (..)
    , ResourceLimit (..)
    , ResourceLimits (..)
    , getResourceLimit
    , setResourceLimit
    )
import System.Posix.Terminal (openPseudoTerminal)
import System.Posix.Types (Fd (..))
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)
import Test.Hspec

#if defined(linux_HOST_OS)
import Foreign.C.Types (CInt (..), CULong (..))

foreign import capi unsafe "sys/prctl.h prctl"
    c_prctl :: CInt -> CULong -> CULong -> CULong -> CULong -> IO CInt

foreign import capi "sys/prctl.h value PR_GET_DUMPABLE"
    prGetDumpable :: CInt

foreign import capi "sys/prctl.h value PR_SET_DUMPABLE"
    prSetDumpable :: CInt
#endif

-- | Whether this platform has the flag that makes a process not dumpable.
dumpableForbidden :: Bool
#if defined(linux_HOST_OS)
dumpableForbidden = True
#else
dumpableForbidden = False
#endif

-- | Whether this process is dumpable; always so where there is no such flag.
isDumpable :: IO Bool
setDumpable :: IO ()
#if defined(linux_HOST_OS)
isDumpable = (== 1) <$> c_prctl prGetDumpable 0 0 0 0
setDumpable = c_prctl prSetDumpable 1 0 0 0 >>= (`shouldBe` 0)
#else
isDumpable = pure True
setDumpable = pure ()
#endif

-- | Whether the core limit of this process lets it write a dump.
limitAllowsDumps :: IO Bool
limitAllowsDumps = do
    limits <- getResourceLimit ResourceCoreFileSize
    pure $ case softLimit limits of
        ResourceLimit 0 -> False
        _ -> True

-- | What of the two is in force: the zero limit, then not dumpable.
inForce :: IO (Bool, Bool)
inForce =
    (,) . not <$> limitAllowsDumps <*> (not <$> isDumpable)

{- | Run the action in a process that dumps, as a program that was just
started does where core dumps are on, and leave the limit as it was.
-}
whileDumping :: IO a -> IO a
whileDumping action =
    bracket (getResourceLimit ResourceCoreFileSize) restore $ \limits -> do
        setResourceLimit
            ResourceCoreFileSize
            limits{softLimit = hardLimit limits}
        setDumpable
        limitAllowsDumps `shouldReturn` True
        isDumpable `shouldReturn` True
        action
  where
    restore limits =
        setResourceLimit ResourceCoreFileSize limits >> setDumpable

-- | Ask until both are in force, for at most ten seconds.
untilInForce :: IO (Bool, Bool)
untilInForce = go (1000 :: Int)
  where
    go left = do
        now <- inForce
        if now == (True, True) || left == 0
            then pure now
            else threadDelay 10000 >> go (left - 1)

spec :: Spec
spec = describe
    "Cardano.Wallet.Tools.Vault.CoreDump: no dump of a process that takes a passphrase"
    $ do
        describe "both settings" bothSettings
        describe "every way the library takes a passphrase" everyWay
        describe "a setting the system refuses" refusals

-- | Each of the two, and what a program started later has of them.
bothSettings :: Spec
bothSettings = do
    it "sets the core limit to zero" $
        whileDumping $ do
            forbidCoreDumps
            limitAllowsDumps `shouldReturn` False

    it "makes the process not dumpable, on Linux" $
        whileDumping $ do
            forbidCoreDumps
            isDumpable `shouldReturn` not dumpableForbidden

    it "leaves a child process the zero limit, and the child works" $
        whileDumping $ do
            forbidCoreDumps
            readProcessWithExitCode "sh" ["-c", "ulimit -c"] ""
                `shouldReturn` (ExitSuccess, "0\n", "")
            -- on Linux it is dumpable again: a process that is not cannot
            -- read its own environment
            when dumpableForbidden $ do
                (own, _, _) <-
                    readProcessWithExitCode "cat" ["/proc/self/environ"] ""
                own `shouldBe` ExitSuccess

-- | The descriptor, the terminal and the development variable.
everyWay :: Spec
everyWay = do
    it
        "has both in force before a byte of a descriptor's passphrase is there to read"
        $ whileDumping
        $ do
            (readEnd, writeEnd) <- createPipe
            answer <- newEmptyMVar
            let Fd descriptor = readEnd
            _ <-
                forkIO $
                    readPassphrase
                        AskOnce
                        (PassphraseDescriptor (fromIntegral descriptor))
                        >>= putMVar answer
            -- nothing has been written: the reader is waiting
            seen <- untilInForce
            writer <- fdToHandle writeEnd
            hPutStr writer "typed later\n"
            hClose writer
            result <- takeMVar answer
            result `shouldBe` mkPassphrase "typed later"
            seen `shouldBe` (True, dumpableForbidden)

    it "has both in force when the descriptor cannot be read" $
        whileDumping $ do
            (readEnd, writeEnd) <- createPipe
            closeFd readEnd
            closeFd writeEnd
            let Fd descriptor = readEnd
            _ <-
                readPassphrase
                    AskOnce
                    (PassphraseDescriptor (fromIntegral descriptor))
            inForce `shouldReturn` (True, dumpableForbidden)

    it
        "has both in force after a passphrase typed on a terminal, asked once or twice"
        $ whileDumping
        $ do
            once <-
                onTerminal [("Vault passphrase: ", "typed\n")] $
                    readPassphrase AskOnce PassphraseTerminal >> inForce
            outcomeResult once `shouldBe` (True, dumpableForbidden)
            twice <-
                onTerminal
                    [ ("New vault passphrase: ", "typed\n")
                    , ("Confirm vault passphrase: ", "typed\n")
                    ]
                    $ readPassphrase AskTwice PassphraseTerminal >> inForce
            outcomeResult twice `shouldBe` (True, dumpableForbidden)

    it
        "has both in force at the prompt of the terminal reader, called alone"
        $ whileDumping
        $ do
            (masterFd, slaveFd) <- openPseudoTerminal
            master <- fdToHandle masterFd
            slave <- fdToHandle slaveFd
            mapM_ (`hSetBuffering` NoBuffering) [master, slave]
            answer <- newEmptyMVar
            _ <-
                forkIO $
                    readTerminalPassphrase AskOnce slaveFd slave
                        >>= putMVar answer
            let prompted seen
                    | "passphrase: " `BC.isInfixOf` seen = pure ()
                    | otherwise =
                        BC.hGetSome master 256 >>= prompted . (seen <>)
            within (prompted "")
            -- nothing has been typed: the reader is waiting
            seen <- inForce
            BC.hPutStr master "typed later\n" >> hFlush master
            result <- within (takeMVar answer)
            mapM_ hClose [slave, master]
            result `shouldBe` mkPassphrase "typed later"
            seen `shouldBe` (True, dumpableForbidden)

    it "has both in force before a vault signer reads the vault file" $
        whileDumping $ do
            let chosen = PassphraseChoice Nothing (Just "from the variable")
                source = SignerVault "no-such-vault.age" chosen Nothing
            resolved <- either (fail . show) pure (resolveSigner 42 source)
            outcome <- openSigner resolved
            void outcome
                `shouldBe` Left "cannot read the vault file: no-such-vault.age"
            inForce `shouldReturn` (True, dumpableForbidden)

    it "leaves a signer read from a key file as it was" $
        whileDumping $ do
            let source = SignerKeyFile "no-such-key.skey"
            resolved <- either (fail . show) pure (resolveSigner 42 source)
            outcome <- openSigner resolved
            void outcome
                `shouldBe` Left "cannot read the signing key file: no-such-key.skey"
            inForce `shouldReturn` (False, False)

    it "has both in force for the passphrase of the development variable" $
        whileDumping $ do
            -- the source the commands read on a development network
            let chosen = PassphraseChoice Nothing (Just "from the variable")
            result <-
                either
                    (fail . show)
                    (readPassphraseFrom AskOnce)
                    (passphraseSourceFor 42 chosen)
            result `shouldBe` mkPassphrase "from the variable"
            inForce `shouldReturn` (True, dumpableForbidden)

-- | What is said, how often, and that the program goes on.
refusals :: Spec
refusals = do
    it "is said once, in one line, and the other settings are still made" $ do
        warned <- newIORef False
        said <- newIORef []
        made <- newIORef (0 :: Int)
        let refused = pure False
            other = modifyIORef' made (+ 1) >> pure True
            call =
                forbidCoreDumpsWith
                    warned
                    (\line -> modifyIORef' said (line :))
                    [refused, other]
        call
        call
        heard <- readIORef said
        length heard `shouldBe` 1
        map (length . T.lines) heard `shouldBe` [1]
        map (T.isInfixOf "core dump") heard `shouldBe` [True]
        readIORef made `shouldReturn` 2

    it "may be a setting that throws, and the exception does not escape" $ do
        warned <- newIORef False
        said <- newIORef []
        forbidCoreDumpsWith
            warned
            (\line -> modifyIORef' said (line :))
            [ioError (userError "the system said no")]
        heard <- readIORef said
        length heard `shouldBe` 1
        map (T.isInfixOf "the system said no") heard `shouldBe` [False]

    it "is not said when every setting is made" $ do
        warned <- newIORef False
        said <- newIORef []
        forbidCoreDumpsWith
            warned
            (\line -> modifyIORef' said (line :))
            [pure True, pure True]
        readIORef said `shouldReturn` []

-- | The action, or a failure after ten seconds.
within :: IO a -> IO a
within action =
    timeout 10000000 action
        >>= maybe (fail "the terminal exchange stalled") pure
