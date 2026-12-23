{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE CPP #-}

{- |
Module      : Cardano.Wallet.Tools.Vault.CoreDump
Description : No core dump of a process that takes a passphrase
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

A core dump is a copy of a process's memory, written to disk or handed to
a collector when the process crashes. Once a passphrase has been taken,
the memory holds it, and soon the key it opens. So a process turns dumps
off before the first byte of a passphrase is read, for as long as it
lives:

* the core limit is set to zero, on Linux and on macOS;
* on Linux the process is also made not dumpable, because a collector
  such as @systemd-coredump@ receives dumps through a pipe, to which the
  kernel does not apply a limit of zero.

The limit is lowered and not the ceiling above it. A program started
later inherits the limit of zero; on Linux it is dumpable again once it
runs, since its memory is its own.
-}
module Cardano.Wallet.Tools.Vault.CoreDump
    ( forbidCoreDumps
    , forbidCoreDumpsWith
    ) where

import Control.Exception (IOException, try)
import Control.Monad (unless)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Text (Text)
import Data.Text.IO qualified as TIO
import System.IO (stderr)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Resource
    ( Resource (ResourceCoreFileSize)
    , ResourceLimit (ResourceLimit)
    , ResourceLimits (softLimit)
    , getResourceLimit
    , setResourceLimit
    )

#if defined(linux_HOST_OS)
import Foreign.C.Types (CInt (..), CULong (..))

foreign import capi unsafe "sys/prctl.h prctl"
    c_prctl :: CInt -> CULong -> CULong -> CULong -> CULong -> IO CInt

foreign import capi "sys/prctl.h value PR_SET_DUMPABLE"
    prSetDumpable :: CInt
#endif

{- | Turn off core dumps of this process, until it ends. A host program
that takes a passphrase by a way of its own calls it before it reads the
passphrase; 'Cardano.Wallet.Tools.Vault.Passphrase.readPassphrase' does.
When the system refuses a setting, one line on standard error says so,
once per process, and the program goes on.
-}
forbidCoreDumps :: IO ()
forbidCoreDumps =
    forbidCoreDumpsWith
        warned
        (TIO.hPutStrLn stderr)
        [zeroCoreLimit, notDumpable]

-- | Whether this process has been warned already.
warned :: IORef Bool
warned = unsafePerformIO (newIORef False)
{-# NOINLINE warned #-}

{- | Make every setting, each saying whether it is in force, and say once
that one was refused: by giving false, or by throwing. The flag and the
place the line goes are given, so that a test can give a refusal.
-}
forbidCoreDumpsWith
    :: IORef Bool
    -- ^ whether the line has been said
    -> (Text -> IO ())
    -- ^ where the line goes
    -> [IO Bool]
    -- ^ the settings, all of them made whatever the others gave
    -> IO ()
forbidCoreDumpsWith said say settings = do
    made <- mapM answered settings
    unless (and made) $ do
        already <- atomicModifyIORef' said (True,)
        -- a standard error that cannot be written does not stop the program
        unless already $
            either (\(_ :: IOException) -> ()) id <$> try (say refusal)
  where
    answered setting =
        either (\(_ :: IOException) -> False) id <$> try setting
    refusal =
        "warning: cannot turn off core dumps of this program: if it crashes, its memory, keys included, may be written to disk"

-- | A core limit of zero.
zeroCoreLimit :: IO Bool
zeroCoreLimit = do
    limits <- getResourceLimit ResourceCoreFileSize
    setResourceLimit
        ResourceCoreFileSize
        limits{softLimit = ResourceLimit 0}
    pure True

-- | Not dumpable, where a process has that setting.
notDumpable :: IO Bool
#if defined(linux_HOST_OS)
notDumpable = (== 0) <$> c_prctl prSetDumpable 0 0 0 0
#else
notDumpable = pure True
#endif
