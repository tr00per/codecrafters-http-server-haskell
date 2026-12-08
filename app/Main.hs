{-# OPTIONS -Wall -Werror #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import           Control.Arrow (first)
import qualified Control.Concurrent as CC (forkIO)
import qualified Control.Exception as E
import           Control.Monad (forever, void)
import qualified Data.ByteString.Char8 as BC
import           Data.Maybe (fromMaybe)
import           Data.List ((!?), find, isPrefixOf, isSuffixOf, stripPrefix)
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
    putStrLn $ "Accepted connection from " <> show clientAddr

    void $ CC.forkIO $
      clientInteraction clientSocket `E.finally` close clientSocket

clientInteraction :: Socket -> IO ()
clientInteraction clientSocket = do
  setSocketOption clientSocket RecvTimeOut 60
  setSocketOption clientSocket SendTimeOut 60

  msg <- recv clientSocket 1460
  let request = parseRequest msg
  print request

  let resp = dispatchOnPath request
  putStrLn (BC.unpack resp)
  sendAll clientSocket resp

dispatchOnPath :: Request -> BC.ByteString
dispatchOnPath req
  | reqPath req == "/"
    = empty200
  | "/echo/" `isPrefixOf` reqPath req
    = echo req
  | "/user-agent" `isSuffixOf` reqPath req
    = echoUA req
  | otherwise
    = empty404

empty200 :: BC.ByteString
empty200 = "HTTP/1.1 200 OK\r\n\r\n"

empty404 :: BC.ByteString
empty404 = "HTTP/1.1 404 Not Found\r\n\r\n"

plain200 :: String -> BC.ByteString
plain200 body = "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: "
              <> BC.pack (show $ length body)
              <> "\r\n\r\n"
              <> BC.pack body

echo :: Request -> BC.ByteString
echo req = plain200 $ "/echo/" `dropPrefix` reqPath req

echoUA :: Request -> BC.ByteString
echoUA req = plain200 $ fromMaybe "" $ findHeader req "User-Agent"

parseRequest :: BC.ByteString -> Request
parseRequest inp = Request method path headers body'
  where
    inp' = splitOn "\r\n" $ BC.unpack inp
    top = maybe [] words $ inp' !? 0

    method = fromMaybe "?" $ top !? 0
    path = fromMaybe "?" $ top !? 1

    (headers, body) = span (/= "") $ drop 1 inp'
    body' = unlines body

findHeader :: Request -> String -> Maybe String
findHeader Request{reqHeaders} key = dropPrefix header <$> find (isPrefixOf header) reqHeaders
  where
    header = key <> ": "

-- | Drop the prefix, if it's there, or return the original string
dropPrefix :: String -> String -> String
dropPrefix prefix inp
  | Just stripped <- prefix `stripPrefix` inp = stripped
  | otherwise                                 = inp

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
