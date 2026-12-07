module Main (main) where

import Api (OperatorCommand (..), operatorCommand, serve)
import Config (Config (..), ConfigRefusal (..), decodeConfig, nonblankValue)
import Control.Exception (IOException, try)
import qualified Data.ByteString as ByteString
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import qualified Data.Text.IO as TextIO
import Eval (evaluate)
import Keys
  ( KeyId, KeyRefusal, Secret, UserId, generateKeyId, generateSecret, issuanceDisplay, operatorKeyCreation
  , operatorKeyRevocation, providerKey, providerKeyVariable
  )
import Network.HTTP.Client.TLS (newTlsManager)
import Runtime (Prompt (..))
import Storage (updateKeyFile)
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  arguments <- getArgs
  case operatorCommand arguments of
    Nothing -> refuse (ExitFailure 2) "usage: judge --config FILE (serve | keys create USER | keys revoke ID | eval)"
    Just (configPath, command) -> do
      loaded <- loadConfig configPath
      case loaded of
        Left (InvalidConfig message) -> refuse (ExitFailure 1) (Text.unpack message)
        Left refusal -> refuse (ExitFailure 1) (show refusal)
        Right config -> operatorResult "prompts" config command >>= exitWith

refuse :: ExitCode -> String -> IO ()
refuse code message = hPutStrLn stderr message >> exitWith code

failure :: String -> IO ExitCode
failure message = ExitFailure 1 <$ hPutStrLn stderr message

loadConfig :: FilePath -> IO (Either ConfigRefusal Config)
loadConfig path = do
  contents <- try (ByteString.readFile path)
  pure $ case contents of
    Left (exception :: IOException) -> Left (InvalidConfig (Text.pack (show exception)))
    Right bytes -> decodeConfig bytes

loadProviderKey :: IO (Either KeyRefusal Secret)
loadProviderKey = providerKey <$> lookupEnv providerKeyVariable

loadPrompt :: FilePath -> FilePath -> IO (Either ConfigRefusal Prompt)
loadPrompt promptDirectory name = do
  contents <- try (ByteString.readFile (promptDirectory </> name))
  pure $ case contents of
    Right bytes | Right text <- Encoding.decodeUtf8' bytes, not (Text.null (Text.strip text)) -> Right (Prompt text)
    Right _ -> Left MissingPrompt
    Left (_ :: IOException) -> Left MissingPrompt

keyFileCommand :: IO (Either KeyRefusal ()) -> IO () -> IO ExitCode
keyFileCommand update display = do
  updated <- try update
  case updated of
    Right (Right ()) -> ExitSuccess <$ display
    Right (Left refusal) -> failure (show refusal)
    Left (_ :: IOException) -> failure "the data folder cannot be read or written"

createKey :: Config -> UserId -> IO ExitCode
createKey config owner = do
  generated <- try ((,) <$> generateKeyId <*> generateSecret)
  case generated of
    Left (_ :: IOException) -> failure "the secure random generator is unavailable"
    Right (keyId, secret) ->
      keyFileCommand
        (updateKeyFile (nonblankValue config.dataDir) (\keys -> operatorKeyCreation keys owner keyId secret))
        (TextIO.putStrLn (issuanceDisplay keyId secret))

revokeKey :: Config -> KeyId -> IO ExitCode
revokeKey config keyId =
  keyFileCommand (updateKeyFile (nonblankValue config.dataDir) (`operatorKeyRevocation` keyId)) (pure ())

operatorResult :: FilePath -> Config -> OperatorCommand -> IO ExitCode
operatorResult promptDirectory config command = case command of
  CreateKey owner -> createKey config owner
  RevokeKey keyId -> revokeKey config keyId
  Serve -> do
    key <- loadProviderKey
    reviewer <- loadPrompt promptDirectory "reviewer.md"
    case (key, reviewer) of
      (Left refusal, _) -> failure (show refusal)
      (_, Left refusal) -> failure (show refusal)
      (Right secret, Right reviewerPrompt) -> do
        served <- try (serve config secret reviewerPrompt)
        let refused (_ :: IOException) = failure "the server cannot listen or use its data folder"
        either refused (const (pure ExitSuccess)) served
  Evaluate -> do
    key <- loadProviderKey
    reviewer <- loadPrompt promptDirectory "reviewer.md"
    matcher <- loadPrompt promptDirectory "matcher.md"
    case (key, reviewer, matcher) of
      (Left refusal, _, _) -> failure (show refusal)
      (_, Left refusal, _) -> failure (show refusal)
      (_, _, Left refusal) -> failure (show refusal)
      (Right secret, Right reviewerPrompt, Right matcherPrompt) -> do
        manager <- newTlsManager
        evaluated <- try (evaluate manager secret config reviewerPrompt matcherPrompt)
        case evaluated of
          Left (_ :: IOException) -> failure "the eval result cannot be saved in the data folder"
          Right (Left refusal) -> failure (show refusal)
          Right (Right (output, goalsMet)) ->
            (if goalsMet then ExitSuccess else ExitFailure 1) <$ ByteString.putStr output
