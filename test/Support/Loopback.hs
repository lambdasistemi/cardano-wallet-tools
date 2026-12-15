{- |
Module      : Support.Loopback
Description : A provider on the loopback interface that records what it is asked
License     : Apache-2.0

A listener on 127.0.0.1, started inside a spec and closed with it: it
answers every request with a 503 and keeps the raw text of each request
it received, so a spec can see what a real program sent, headers
included. Nothing leaves the machine.
-}
module Support.Loopback
    ( withLoopback
    ) where

import Control.Concurrent (forkIO, killThread)
import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (forever, void)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BC
import Data.IORef
import Network.Socket
    ( Family (AF_INET)
    , SockAddr (SockAddrInet)
    , SocketType (Stream)
    , accept
    , bind
    , close
    , defaultProtocol
    , listen
    , socket
    , socketPort
    , tupleToHostAddress
    )
import Network.Socket.ByteString (recv, sendAll)

{- | Run an action with the URL of a listener on a port of the loopback
interface and a way to read the requests it has received, oldest first.
-}
withLoopback :: (String -> IO [ByteString] -> IO a) -> IO a
withLoopback action =
    bracket open close $ \listener -> do
        port <- socketPort listener
        seen <- newIORef []
        server <- forkIO . forever $ do
            (connection, _) <- accept listener
            void . forkIO $
                ( do
                    request <- recv connection 65536
                    modifyIORef' seen (<> [request])
                    sendAll connection response
                )
                    `finally` void (try (close connection) :: IO (Either SomeException ()))
        action
            ("http://127.0.0.1:" <> show port <> "/api/v1")
            (readIORef seen)
            `finally` killThread server
  where
    open = do
        listener <- socket AF_INET Stream defaultProtocol
        bind listener (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
        listen listener 8
        pure listener
    response =
        BC.pack
            "HTTP/1.1 503 Service Unavailable\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
