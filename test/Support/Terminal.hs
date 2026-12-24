{- |
Module      : Support.Terminal
Description : Run a command in a process of its own, on a terminal that a person answers, or on none
License     : Apache-2.0

A command that asks a question asks it on @\/dev\/tty@, the terminal of
the process, and shows its standard error on the same terminal. A spec
cannot answer on the terminal it is run from, and must not wait for
one. So the command runs in a child process that is the leader of a new
session: its controlling terminal is a pseudo terminal, its standard
error is that terminal, and this process plays the person: it reads what
the terminal shows and types an answer only after the text that asks for
it has appeared. What the terminal showed, in order, is the transcript.
An answer typed ahead is never available, so a command that asks before
it has shown what it asks about is seen asking early.

The child writes what the command did to a file; this process reads it
back. Nothing here waits for ever: thirty seconds without the text a
step waits for, and the child is killed and the spec fails with the
transcript.
-}
module Support.Terminal
    ( Outcome (..)
    , Step
    , onTerminal
    , onTerminalOn
    , withoutTerminal
    , positions
    , inOrder
    ) where

import Control.Concurrent (threadDelay)
import Control.Exception
    ( IOException
    , SomeException
    , displayException
    , try
    )
import Control.Monad (unless, void, when)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf, tails)
import Data.Maybe (isNothing)
import GHC.IO.Handle (hDuplicateTo)
import Support.Vault (withTempDir)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO
    ( BufferMode (..)
    , Handle
    , hClose
    , hFlush
    , hPutStr
    , hSetBuffering
    , hWaitForInput
    , stderr
    , stdout
    )
import System.Posix.IO
    ( OpenMode (ReadWrite, WriteOnly)
    , closeFd
    , defaultFileFlags
    , fdToHandle
    , openFd
    )
import System.Posix.Process
    ( ProcessStatus (..)
    , createSession
    , exitImmediately
    , forkProcess
    , getProcessStatus
    )
import System.Posix.Signals (sigKILL, signalProcess)
import System.Posix.Terminal
    ( getSlaveTerminalName
    , openPseudoTerminal
    )
import System.Posix.Types (ProcessID)
import Test.Hspec (Expectation, expectationFailure)

-- | What the command did and what the terminal showed, in order.
data Outcome a = Outcome
    { outcomeResult :: a
    -- ^ what the command gave back
    , outcomeTerminal :: String
    -- ^ everything shown on the terminal: standard error, the questions,
    -- and the echo of what was typed where the terminal echoes
    }
    deriving stock (Eq, Show)

-- | The text a step waits to see on the terminal, and what is typed then.
type Step = (String, String)

{- | Run the command with a new pseudo terminal as its controlling terminal
and as its standard error, and answer it: each step waits for its text to
appear on the terminal after the text of the step before, then types
its answer.
-}
onTerminal
    :: (Show a, Read a) => [Step] -> IO a -> IO (Outcome a)
onTerminal = onTerminalOn [stderr]

{- | The same, with the terminal put in place of the given streams of the
command: its standard error, its standard output, or both. Standard output
is flushed when the command ends.
-}
onTerminalOn
    :: (Show a, Read a) => [Handle] -> [Step] -> IO a -> IO (Outcome a)
onTerminalOn streams steps command = withTempDir "terminal" $ \dir -> do
    (master, slave) <- openPseudoTerminal
    name <- getSlaveTerminalName master
    masterHandle <- fdToHandle master
    hSetBuffering masterHandle NoBuffering
    let resultFile = dir </> "result"
    child <- forkProcess $ finish resultFile $ do
        void createSession
        closeFd slave
        -- a session leader without a terminal that opens one takes it
        void (openFd name ReadWrite defaultFileFlags)
        -- by the handle, whatever descriptor earlier captures left it on
        writing <- openFd name WriteOnly defaultFileFlags >>= fdToHandle
        mapM_ (hDuplicateTo writing) streams
        command
    -- our own side of the terminal stays open until all is read: what a
    -- command that ends at once wrote would be lost with the last holder
    watched <- watch child
    shown <- answer masterHandle (alive watched) steps
    case shown of
        Left (stuck, transcript) -> do
            running <- alive watched
            when running $ do
                signalProcess sigKILL child
                void (getProcessStatus True False child)
            left <- try (readFile resultFile) :: IO (Either IOException String)
            closeFd slave
            expectationFailure
                ( "the terminal never showed "
                    <> show stuck
                    <> "; it showed: "
                    <> show transcript
                    <> either (const "") ("; the command left: " <>) left
                )
            error "unreachable"
        Right transcript -> do
            ended <- waitFor watched
            said <- pending masterHandle
            closeFd slave
            rest <- drain masterHandle
            void (try (hClose masterHandle) :: IO (Either IOException ()))
            result <- readResult ended resultFile
            pure (Outcome result (transcript <> said <> rest))

{- | Read the terminal and type the answers: the transcript when every step
was answered, or the text that did not come and what was shown by then.
-}
answer
    :: Handle -> IO Bool -> [Step] -> IO (Either (String, String) String)
answer terminal running = go "" 0 (300 :: Int)
  where
    go seen _ _ [] = pure (Right seen)
    go seen from patience steps@((text, typed) : rest) =
        case end' text (drop from seen) of
            Just end -> do
                hPutStr terminal typed
                go seen (from + end) 300 rest
            Nothing
                | patience == 0 -> pure (Left (text, seen))
                | otherwise ->
                    more >>= \case
                        Nothing -> pure (Left (text, seen))
                        Just chunk ->
                            go
                                (seen <> chunk)
                                from
                                (if null chunk then patience - 1 else patience)
                                steps
    more =
        try (hWaitForInput terminal 100) >>= \case
            Left (_ :: IOException) -> endOrWait
            Right False ->
                running >>= \case
                    True -> pure (Just "")
                    -- it has ended: what came last, then nothing more
                    False -> do
                        left <- pending terminal
                        pure (if null left then Nothing else Just left)
            Right True ->
                try (BS.hGetNonBlocking terminal 4096) >>= \case
                    Left (_ :: IOException) -> endOrWait
                    Right chunk -> pure (Just (BC.unpack chunk))
    -- a terminal nobody holds the other side of yet reads as ended: while
    -- the command runs that is not its end
    endOrWait =
        running >>= \case
            True -> threadDelay 50000 >> pure (Just "")
            False -> pure Nothing
    end' needle haystack =
        case [ i + length needle
             | (i, rest) <- zip [0 ..] (tails haystack)
             , needle `isPrefixOf` rest
             ] of
            end : _ -> Just end
            [] -> Nothing

-- | What the terminal holds now, without waiting for more to come.
pending :: Handle -> IO String
pending terminal =
    try (hWaitForInput terminal 100) >>= \case
        Right True ->
            try (BS.hGetNonBlocking terminal 4096) >>= \case
                Right chunk
                    | not (BS.null chunk) ->
                        (BC.unpack chunk <>) <$> pending terminal
                Right _ -> pure ""
                Left (_ :: IOException) -> pure ""
        Right False -> pure ""
        Left (_ :: IOException) -> pure ""

-- | What is left on the terminal once the command has ended.
drain :: Handle -> IO String
drain terminal =
    -- nobody holds the other side any more: what is left is read, and then
    -- reading ends with an error
    try (BS.hGetSome terminal 4096) >>= \case
        Right chunk
            | not (BS.null chunk) ->
                (BC.unpack chunk <>) <$> drain terminal
        Right _ -> pure ""
        Left (_ :: IOException) -> pure ""

{- | Run the command with no controlling terminal at all, as a program
started by a scheduler is: opening @\/dev\/tty@ fails.
-}
withoutTerminal :: (Show a, Read a) => IO a -> IO a
withoutTerminal command = withTempDir "terminal" $ \dir -> do
    let resultFile = dir </> "result"
    child <-
        forkProcess $ finish resultFile (void createSession >> command)
    watched <- watch child
    ended <- waitFor watched
    readResult ended resultFile

-- | What the child leaves: the result, or what stopped it.
finish :: (Show a) => FilePath -> IO a -> IO ()
finish file command = do
    outcome <- try @SomeException command
    writeFile file $ case outcome of
        Right result -> "ok\n" <> show result
        Left failure -> "failed\n" <> displayException failure
    hFlush stderr
    hFlush stdout
    exitImmediately ExitSuccess

-- | A child process and what is known of how it ended.
data Watched = Watched ProcessID (IORef (Maybe ProcessStatus))

watch :: ProcessID -> IO Watched
watch child = Watched child <$> newIORef Nothing

-- | How the child ended, once it has; asking again gives the same.
ended' :: Watched -> IO (Maybe ProcessStatus)
ended' (Watched child ref) =
    readIORef ref >>= \case
        Just status -> pure (Just status)
        Nothing -> do
            status <- getProcessStatus False False child
            writeIORef ref status
            pure status

-- | Whether the child still runs.
alive :: Watched -> IO Bool
alive watched = isNothing <$> ended' watched

-- | Wait for the child, at most thirty seconds, then kill it.
waitFor :: Watched -> IO Bool
waitFor watched@(Watched child _) = go (300 :: Int)
  where
    go 0 =
        signalProcess sigKILL child
            >> void (getProcessStatus True False child)
            >> pure False
    go n =
        ended' watched >>= \case
            Just (Exited ExitSuccess) -> pure True
            Just _ -> pure False
            Nothing -> threadDelay 100000 >> go (n - 1)

readResult :: (Read a) => Bool -> FilePath -> IO a
readResult ended file
    | ended = do
        text <- readFile file
        case break (== '\n') text of
            ("ok", _ : result) -> pure (read result)
            (_, _ : failure) -> do
                expectationFailure
                    ("the command stopped in its process: " <> failure)
                error "unreachable"
            _ -> error "Support.Terminal: no result"
    | otherwise = do
        expectationFailure
            "the command did not end in thirty seconds, or its process failed"
        error "unreachable"

-- | Where a text starts in another, every place.
positions :: String -> String -> [Int]
positions needle haystack =
    [ i | (i, rest) <- zip [0 ..] (tails haystack), needle `isPrefixOf` rest
    ]

{- | On the transcript of a terminal: every text is there, and each comes
after the one before it.
-}
inOrder :: String -> [String] -> Expectation
inOrder transcript texts = do
    let found = [take 1 (positions text transcript) | text <- texts]
    let at = concat found
        inOrder' = and (zipWith (<) at (drop 1 at))
    unless (not (any null found) && inOrder') $
        expectationFailure
            ( "the terminal did not show "
                <> show texts
                <> " in that order; it showed "
                <> show transcript
                <> " (places "
                <> show found
                <> ")"
            )
