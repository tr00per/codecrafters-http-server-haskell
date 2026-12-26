{-# OPTIONS -Wall -Werror #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Main (main) where

import           Control.Arrow (first)
import qualified Control.Concurrent as CC (forkIO)
import qualified Control.Exception as E
import           Control.Monad (forever, void)
import qualified Data.ByteString.Char8 as BC
import           Data.Maybe (fromMaybe)
import           Data.List ((!?), elemIndex, find, isPrefixOf, isSuffixOf, stripPrefix)
import           Network.Socket
import           Network.Socket.ByteString (recv, sendAll)
import           System.Environment (getArgs)
import           System.IO (BufferMode (NoBuffering), hSetBuffering, stdout, stderr)

--------------------------------------------------------------------------------
-- Structures
--------------------------------------------------------------------------------

data Config
  = Config
  { cfgHost :: String
  , cfgPort :: Int
  , cfgFiles :: Maybe String
  }
  deriving Show

data Request
  = Request
  { reqMethod :: String
  , reqPath :: String
  , reqHeaders :: [String]
  , reqBody :: String
  }
  deriving Show

parseConfig :: [String] -> Config
parseConfig args = Config{..}
  where
    cfgHost = "127.0.0.1"
    cfgPort = maybe 4221 read $ findArg "port" args
    cfgFiles = findArg "directory" args

--------------------------------------------------------------------------------
-- MAIN
--------------------------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout NoBuffering
  hSetBuffering stderr NoBuffering

  args <- getArgs

  let cfg = parseConfig args
  print cfg

  BC.putStrLn $ "Listening on " <> BC.pack (cfgHost cfg) <> ":" <> BC.pack (show $ cfgPort cfg)

  (addrInfo:_) <- getAddrInfo Nothing (Just $ cfgHost cfg) (Just $ show $ cfgPort cfg)

  serverSocket <- socket (addrFamily addrInfo) Stream defaultProtocol

  setSocketOption serverSocket ReuseAddr 1
  withFdSocket serverSocket setCloseOnExecIfNeeded

  bind serverSocket $ addrAddress addrInfo
  listen serverSocket 5

  forever $ do
    (clientSocket, clientAddr) <- accept serverSocket
    putStrLn $ "Accepted connection from " <> show clientAddr

    void $ CC.forkIO $
      clientInteraction cfg clientSocket `E.finally` close clientSocket

clientInteraction :: Config -> Socket -> IO ()
clientInteraction cfg clientSocket = do
  setSocketOption clientSocket RecvTimeOut 60
  setSocketOption clientSocket SendTimeOut 60

  msg <- recv clientSocket 1460
  let request = parseRequest msg
  print request

  resp <- dispatchOnPath cfg request
  putStrLn (BC.unpack resp)
  sendAll clientSocket resp

dispatchOnPath :: Config -> Request -> IO BC.ByteString
dispatchOnPath cfg req
  | reqPath req == "/"
    = pure empty200
  | "/echo/" `isPrefixOf` reqPath req
    = pure $ echo req
  | "/user-agent" `isSuffixOf` reqPath req
    = pure $ echoUA req
  | "/files/" `isPrefixOf` reqPath req
    = case reqMethod req of
        "POST" -> saveFile cfg req
        _      -> serveFile cfg req
  | otherwise
    = pure $ empty404

--------------------------------------------------------------------------------
-- Responses
--------------------------------------------------------------------------------

empty200 :: BC.ByteString
empty200 = "HTTP/1.1 200 OK\r\n\r\n"

empty400 :: BC.ByteString
empty400 = "HTTP/1.1 400 Nad Request\r\n\r\n"

empty404 :: BC.ByteString
empty404 = "HTTP/1.1 404 Not Found\r\n\r\n"

empty201 :: BC.ByteString
empty201 = "HTTP/1.1 201 Created\r\n\r\n"

empty503 :: BC.ByteString
empty503 = "HTTP/1.1 503 Service Unavailable\r\n\r\n"

plain200 :: String -> BC.ByteString
plain200 body = "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: "
              <> BC.pack (show $ length body)
              <> "\r\n\r\n"
              <> BC.pack body

file200 :: BC.ByteString -> BC.ByteString
file200 body = "HTTP/1.1 200 OK\r\nContent-Type: application/octet-stream\r\nContent-Length: "
             <> BC.pack (show $ BC.length body)
             <> "\r\n\r\n"
             <> body

--------------------------------------------------------------------------------
-- Handlers
--------------------------------------------------------------------------------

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
    body' = unlines $ drop 1 body

serveFile :: Config -> Request -> IO BC.ByteString
serveFile (cfgFiles -> Nothing) _ = do
  putStrLn "File serving dir wasn't specified."
  pure empty404
serveFile (cfgFiles -> Just fileRoot) req = do
  let target = "/files/" `dropPrefix` reqPath req
  -- some sanitization of the target path would be nice...
  contents <- E.try $ BC.readFile (fileRoot <> "/" <> target)
  case contents of
    Left (_ :: IOError) -> pure empty404
    Right x             -> pure $ file200 x

saveFile :: Config -> Request -> IO BC.ByteString
saveFile (cfgFiles -> Nothing) _ = do
  putStrLn "File serving dir wasn't specified."
  pure empty503
saveFile (cfgFiles -> Just fileRoot) req = do
  let size = maybe (0 :: Int) read $ findHeader req "Content-Length"
      is = headerIs req
      target = "/files/" `dropPrefix` reqPath req -- lacks sanitization of the target path
  if "Content-Type" `is` "application/octet-stream" && size > 0
    then do
      BC.writeFile (fileRoot <> "/" <> target) (BC.pack $ take size $ reqBody req)
      pure empty201
    else pure empty400

--------------------------------------------------------------------------------
-- Utils
--------------------------------------------------------------------------------

findArg :: String -> [String] -> Maybe String
findArg name args = ((args !?) . (+1)) =<< (elemIndex ("--" <> name) args)

findHeader :: Request -> String -> Maybe String
findHeader Request{reqHeaders} key = dropPrefix header <$> find (isPrefixOf header) reqHeaders
  where
    header = key <> ": "

headerIs :: Request -> String -> String -> Bool
headerIs req key val = findHeader req key == Just val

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

{- TODO

Access log

%h	Remote hostname or IP address
%l	Remote logname, if available
%u	Authenticated username, if available
%t	Time of the request
%r	Request line, such as method, path, and protocol
%>s	Final HTTP status code
%b	Response size in bytes

-}
