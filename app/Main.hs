{-# OPTIONS -Wall -Werror #-}
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import           Control.Arrow (first)
import qualified Control.Exception as E
import           Control.Monad (forever)
import qualified Data.ByteString.Char8 as BC
import           Data.List (isPrefixOf)
import           Network.Socket
import           Network.Socket.ByteString (recv, sendAll)
import           System.IO (BufferMode (NoBuffering), hSetBuffering, stdout, stderr)

data Request
  = Request
  { reqMethod :: String
  , reqPath :: String
  , reqHeaders :: [String]
  , reqBody :: String
  }
  deriving Show

main :: IO ()
main = do
  hSetBuffering stdout NoBuffering
  hSetBuffering stderr NoBuffering

  BC.putStrLn "Logs from your program will appear here"

  let host = "127.0.0.1"
      port = "4221"

  BC.putStrLn $ "Listening on " <> BC.pack host <> ":" <> BC.pack port

  (addrInfo:_) <- getAddrInfo Nothing (Just host) (Just port)

  serverSocket <- socket (addrFamily addrInfo) Stream defaultProtocol

  setSocketOption serverSocket ReuseAddr 1
  withFdSocket serverSocket setCloseOnExecIfNeeded

  bind serverSocket $ addrAddress addrInfo
  listen serverSocket 5

  forever $ do
    (clientSocket, clientAddr) <- accept serverSocket
    BC.putStrLn $ "Accepted connection from " <> BC.pack (show clientAddr) <> "."

    clientInteraction clientSocket `E.finally` close clientSocket

clientInteraction :: Socket -> IO ()
clientInteraction clientSocket = do
  setSocketOption clientSocket RecvTimeOut 60
  setSocketOption clientSocket SendTimeOut 60

  msg <- recv clientSocket 1460
  let request = parseRequest msg
  print request

  if reqPath request == "/"
    then sendAll clientSocket respond200
    else sendAll clientSocket respond404

respond200 :: BC.ByteString
respond200 = "HTTP/1.1 200 OK\r\n\r\n"

respond404 :: BC.ByteString
respond404 = "HTTP/1.1 404 Not Found\r\n\r\n"

parseRequest :: BC.ByteString -> Request
parseRequest inp = Request method path headers body'
  where
    inp' = splitOn "\r\n" $ BC.unpack inp
    top = words $ inp' !! 0

    method = top !! 0
    path = top !! 1

    (headers, body) = span (/= "") $ drop 1 inp'
    body' = unlines $ drop 1 body

-- | Stolen from the 'extra' package
splitOn :: Eq a => [a] -> [a] -> [[a]]
splitOn [] _ = error "splitOn, needle may not be empty"
splitOn _ [] = [[]]
splitOn needle haystack = a : if null b then [] else splitOn needle $ drop (length needle) b
    where (a,b) = breakOn needle haystack

-- | Stolen from the 'extra' package
breakOn :: Eq a => [a] -> [a] -> ([a], [a])
breakOn needle haystack | needle `isPrefixOf` haystack = ([], haystack)
breakOn _ [] = ([], [])
breakOn needle (x:xs) = first (x:) $ breakOn needle xs
