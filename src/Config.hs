module Config
  ( Bytes (..), FileCount (..), LineCount (..), ReviewCount (..), Microdollars (..), Seconds (..), Tokens (..)
  , CallCount (..), BugCount (..), AlarmCount (..), Model (..), Provider (..), ProviderUrl (..), PromptVersion (..)
  , CasesPath (..), Host (..), Port, DataDir (..), Positive, Nonblank, ConfigKey (..)
  , InputConfig (..), RuntimeConfig (..), EvalConfig (..), Config (..), ConfigRefusal (..)
  , positiveValue, nonblankValue, portNumber, decodeConfig
  ) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (parseMaybe, parseJSON)
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Yaml as Yaml
import Numeric.Natural (Natural)

newtype Bytes = Bytes Natural deriving (Eq, Ord, Show)

newtype FileCount = FileCount Natural deriving (Eq, Ord, Show)

newtype LineCount = LineCount Natural deriving (Eq, Ord, Show)

newtype ReviewCount = ReviewCount Natural deriving (Eq, Ord, Show)

newtype Microdollars = Microdollars Natural deriving (Eq, Ord, Show)

newtype Seconds = Seconds Natural deriving (Eq, Ord, Show)

newtype Tokens = Tokens Natural deriving (Eq, Ord, Show)

newtype CallCount = CallCount Natural deriving (Eq, Ord, Show)

newtype BugCount = BugCount Natural deriving (Eq, Ord, Show)

newtype AlarmCount = AlarmCount Natural deriving (Eq, Ord, Show)

newtype Model = Model Text deriving (Eq, Ord, Show)

newtype Provider = Provider Text deriving (Eq, Ord, Show)

newtype ProviderUrl = ProviderUrl Text deriving (Eq, Ord, Show)

newtype PromptVersion = PromptVersion Text deriving (Eq, Ord, Show)

newtype CasesPath = CasesPath FilePath deriving (Eq, Ord, Show)

newtype Host = Host Text deriving (Eq, Ord, Show)

newtype Port = Port Natural deriving (Eq, Ord, Show)

newtype DataDir = DataDir FilePath deriving (Eq, Ord, Show)

newtype Positive a = Positive a deriving (Eq, Ord, Show)

newtype Nonblank a = Nonblank a deriving (Eq, Ord, Show)

newtype ConfigKey = ConfigKey Text deriving (Eq, Show)

data InputConfig = InputConfig
  { requestBytes :: Positive Bytes
  , compressedBytes :: Positive Bytes
  , unpackedBytes :: Positive Bytes
  , archiveFiles :: Positive FileCount
  , perFileBytes :: Positive Bytes
  , patchBytes :: Positive Bytes
  , changedLines :: Positive LineCount
  , changedFiles :: Positive FileCount
  }
  deriving (Eq, Show)

data RuntimeConfig = RuntimeConfig
  { concurrentReviews :: Positive ReviewCount
  , waitingReviews :: Positive ReviewCount
  , waitingReviewsPerUser :: Positive ReviewCount
  , reviewCostMicrodollars :: Positive Microdollars
  , startTokens :: Positive Tokens
  , toolOutputBytes :: Positive Bytes
  , modelCalls :: Positive CallCount
  , runningSeconds :: Positive Seconds
  , model :: Nonblank Model
  , provider :: Nonblank Provider
  , providerUrl :: Nonblank ProviderUrl
  , reviewerPromptVersion :: Nonblank PromptVersion
  }
  deriving (Eq, Show)

data EvalConfig = EvalConfig
  { casesPath :: Nonblank CasesPath
  , matcherModel :: Nonblank Model
  , matcherPromptVersion :: Nonblank PromptVersion
  , minimumHits :: Positive BugCount
  , maximumFalseAlarms :: AlarmCount
  , timedChangeLines :: Positive LineCount
  , targetMedianSeconds :: Positive Seconds
  }
  deriving (Eq, Show)

data Config = Config
  { host :: Nonblank Host
  , port :: Port
  , dataDir :: Nonblank DataDir
  , input :: InputConfig
  , runtime :: RuntimeConfig
  , eval :: EvalConfig
  }
  deriving (Eq, Show)

data ConfigRefusal
  = MalformedYaml
  | NotAnObject
  | MissingKey ConfigKey
  | UnknownKey ConfigKey
  | WrongType ConfigKey
  | NotPositive ConfigKey
  | BlankValue ConfigKey
  | PortOutOfRange
  | MissingPrompt
  deriving (Eq, Show)

positiveValue :: Positive a -> a
positiveValue (Positive value) = value

nonblankValue :: Nonblank a -> a
nonblankValue (Nonblank value) = value

portNumber :: Port -> Natural
portNumber (Port number) = number

type Fields = KeyMap.KeyMap Value

configKeys :: [String]
configKeys =
  [ "host", "port", "dataDir"
  , "requestBytes", "compressedBytes", "unpackedBytes", "archiveFiles", "perFileBytes", "patchBytes", "changedLines"
  , "changedFiles"
  , "concurrentReviews", "waitingReviews", "waitingReviewsPerUser", "reviewCostMicrodollars", "startTokens"
  , "toolOutputBytes", "modelCalls", "runningSeconds", "model", "provider", "providerUrl", "reviewerPromptVersion"
  , "casesPath", "matcherModel", "matcherPromptVersion", "minimumHits", "maximumFalseAlarms", "timedChangeLines"
  , "targetMedianSeconds"
  ]

knownKey :: Key.Key -> Either ConfigRefusal ()
knownKey key
  | Key.toString key `elem` configKeys = Right ()
  | otherwise = Left (UnknownKey (ConfigKey (Key.toText key)))

configKey :: String -> ConfigKey
configKey name = ConfigKey (Text.pack name)

field :: Fields -> String -> Either ConfigRefusal Value
field fields name = maybe (Left (MissingKey (configKey name))) Right (KeyMap.lookup (Key.fromString name) fields)

integer :: Fields -> String -> Either ConfigRefusal Integer
integer fields name = do
  value <- field fields name
  maybe (Left (WrongType (configKey name))) Right (parseMaybe parseJSON value)

natural :: (Natural -> a) -> Fields -> String -> Either ConfigRefusal a
natural wrap fields name = do
  number <- integer fields name
  if number < 0 then Left (WrongType (configKey name)) else Right (wrap (fromInteger number))

positive :: (Natural -> a) -> Fields -> String -> Either ConfigRefusal (Positive a)
positive wrap fields name = do
  number <- integer fields name
  if number <= 0 then Left (NotPositive (configKey name)) else Right (Positive (wrap (fromInteger number)))

nonblank :: (Text -> a) -> Fields -> String -> Either ConfigRefusal (Nonblank a)
nonblank wrap fields name = do
  value <- field fields name
  case value of
    String text
      | Text.null (Text.strip text) -> Left (BlankValue (configKey name))
      | otherwise -> Right (Nonblank (wrap text))
    _ -> Left (WrongType (configKey name))

listenPort :: Fields -> Either ConfigRefusal Port
listenPort fields = do
  number <- integer fields "port"
  if number < 1 || number > 65535 then Left PortOutOfRange else Right (Port (fromInteger number))

inputConfig :: Fields -> Either ConfigRefusal InputConfig
inputConfig fields =
  InputConfig
    <$> positive Bytes fields "requestBytes"
    <*> positive Bytes fields "compressedBytes"
    <*> positive Bytes fields "unpackedBytes"
    <*> positive FileCount fields "archiveFiles"
    <*> positive Bytes fields "perFileBytes"
    <*> positive Bytes fields "patchBytes"
    <*> positive LineCount fields "changedLines"
    <*> positive FileCount fields "changedFiles"

runtimeConfig :: Fields -> Either ConfigRefusal RuntimeConfig
runtimeConfig fields =
  RuntimeConfig
    <$> positive ReviewCount fields "concurrentReviews"
    <*> positive ReviewCount fields "waitingReviews"
    <*> positive ReviewCount fields "waitingReviewsPerUser"
    <*> positive Microdollars fields "reviewCostMicrodollars"
    <*> positive Tokens fields "startTokens"
    <*> positive Bytes fields "toolOutputBytes"
    <*> positive CallCount fields "modelCalls"
    <*> positive Seconds fields "runningSeconds"
    <*> nonblank Model fields "model"
    <*> nonblank Provider fields "provider"
    <*> nonblank ProviderUrl fields "providerUrl"
    <*> nonblank PromptVersion fields "reviewerPromptVersion"

evalConfig :: Fields -> Either ConfigRefusal EvalConfig
evalConfig fields =
  EvalConfig
    <$> nonblank (CasesPath . Text.unpack) fields "casesPath"
    <*> nonblank Model fields "matcherModel"
    <*> nonblank PromptVersion fields "matcherPromptVersion"
    <*> positive BugCount fields "minimumHits"
    <*> natural AlarmCount fields "maximumFalseAlarms"
    <*> positive LineCount fields "timedChangeLines"
    <*> positive Seconds fields "targetMedianSeconds"

decodeConfig :: ByteString -> Either ConfigRefusal Config
decodeConfig bytes = do
  value <- either (const (Left MalformedYaml)) Right (Yaml.decodeEither' bytes)
  fields <- case value of
    Object object -> Right object
    _ -> Left NotAnObject
  traverse_ knownKey (KeyMap.keys fields)
  Config
    <$> nonblank Host fields "host"
    <*> listenPort fields
    <*> nonblank (DataDir . Text.unpack) fields "dataDir"
    <*> inputConfig fields
    <*> runtimeConfig fields
    <*> evalConfig fields
