module Main (main) where

import Api (OperatorCommand)
import Config (Config, ConfigRefusal)
import Keys (KeyId, KeyRefusal, Secret, UserId)
import Runtime (Prompt)
import System.Exit (ExitCode)

main :: IO ()

loadConfig :: FilePath -> IO (Either ConfigRefusal Config)

loadProviderKey :: IO (Either KeyRefusal Secret)

loadPrompt :: FilePath -> FilePath -> IO (Either ConfigRefusal Prompt)

createKey :: Config -> UserId -> IO ExitCode

revokeKey :: Config -> KeyId -> IO ExitCode

operatorResult :: FilePath -> Config -> OperatorCommand -> IO ExitCode
