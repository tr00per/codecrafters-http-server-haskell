{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Control.Exception as E

import           Control.Monad (forever)
import qualified Data.ByteString.Char8 as BC
import           Network.Socket
import           Network.Socket.ByteString (recv, sendAll)
import           System.IO (BufferMode (NoBuffering), hSetBuffering, stdout, stderr)

main :: IO ()
main = do
    -- Disable output buffering
    hSetBuffering stdout NoBuffering
    hSetBuffering stderr NoBuffering

    -- You can use print statements as follows for debugging, they'll be visible when running tests.
    BC.putStrLn "Logs from your program will appear here"

    let host = "127.0.0.1"
        port = "4221"

    BC.putStrLn $ "Listening on " <> BC.pack host <> ":" <> BC.pack port

    -- Get address information for the given host and port
    addrInfo <- getAddrInfo Nothing (Just host) (Just port)

    serverSocket <- socket (addrFamily $ head addrInfo) Stream defaultProtocol

    -- extra settings directly from the documentation
    setSocketOption serverSocket ReuseAddr 1
    withFdSocket serverSocket setCloseOnExecIfNeeded

    bind serverSocket $ addrAddress $ head addrInfo
    listen serverSocket 5

    -- Accept connections and handle them forever
    forever $ do
        (clientSocket, clientAddr) <- accept serverSocket
        BC.putStrLn $ "Accepted connection from " <> BC.pack (show clientAddr) <> "."
        -- Handle the clientSocket as needed...

        msg <- recv clientSocket 1024
        sendAll clientSocket emptyOK

        close clientSocket

emptyOK = "HTTP/1.1 200 OK\r\n\r\n"
