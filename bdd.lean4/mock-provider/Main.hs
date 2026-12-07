{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (modifyMVar, newMVar)
import Control.Exception (bracket)
import Data.Aeson (Value, eitherDecode, encode, object, (.=))
import qualified Data.ByteString.Char8 as Text
import qualified Data.ByteString.Lazy as Bytes
import Network.HTTP.Types (hContentType, mkStatus, status500)
import Network.Socket
  ( Family (AF_INET), SockAddr (SockAddrInet), Socket, SocketType (Stream)
  , bind, close, defaultProtocol, getSocketName, listen, socket, tupleToHostAddress
  )
import Network.Wai (rawPathInfo, requestMethod, responseLBS, strictRequestBody)
import Network.Wai.Handler.Warp (defaultSettings, runSettingsSocket, setBeforeMainLoop)
import System.Directory (renameFile)
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [script, portFile, callsFile] -> serve script portFile callsFile
    _ -> fail "usage: judge-bdd-mock SCRIPT PORT_FILE CALLS_FILE"

serve :: FilePath -> FilePath -> FilePath -> IO ()
serve script portFile callsFile = do
  bytes <- Bytes.readFile script
  replies <- either fail pure (eitherDecode bytes :: Either String [(String, Int, Int, Value)])
  state <- newMVar (replies, [] :: [Value])
  Bytes.writeFile callsFile "[]"
  bracket loopbackPort (close . snd) $ \(port, listener) -> do
    judgePort <- bracket loopbackPort (close . snd) (pure . fst)
    let ready = writeFile portFile (show port ++ " " ++ show judgePort ++ "\n")
    runSettingsSocket (setBeforeMainLoop ready defaultSettings) listener $ \request respond -> do
      rawBody <- strictRequestBody request
      arrival <- getPOSIXTime
      let observed = object
            [ "atMs" .= (floor (arrival * 1000) :: Integer)
            , "method" .= Text.unpack (requestMethod request)
            , "path" .= Text.unpack (rawPathInfo request)
            , "body" .= either (const Nothing) Just (eitherDecode rawBody :: Either String Value)
            ]
      reply <- modifyMVar state $ \(pending, calls) -> do
        let updated = observed : calls
        let nextFile = callsFile ++ ".new"
        Bytes.writeFile nextFile (encode (reverse updated))
        renameFile nextFile callsFile
        let marked (marker, _, _, _) = Text.pack marker `Text.isInfixOf` Bytes.toStrict rawBody
        pure $ case break marked pending of
          (_, []) -> ((pending, updated), Nothing)
          (before, next : after) -> ((before ++ after, updated), Just next)
      case reply of
        Nothing -> respond (responseLBS status500 [] "unexpected provider call")
        Just (_, delay, status, body) -> do
          threadDelay (delay * 1000)
          respond (responseLBS (mkStatus status "") [(hContentType, "application/json")] (encode body))

loopbackPort :: IO (Int, Socket)
loopbackPort = do
  listener <- socket AF_INET Stream defaultProtocol
  bind listener (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  listen listener 16
  address <- getSocketName listener
  case address of
    SockAddrInet port _ -> pure (fromIntegral port, listener)
    _ -> fail "expected an IPv4 loopback listener"
