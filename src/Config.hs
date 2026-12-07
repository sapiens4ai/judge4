module Config
  ( Bytes (..), FileCount (..), LineCount (..), ReviewCount (..), Microdollars (..), Seconds (..), Tokens (..)
  , CallCount (..), BugCount (..), AlarmCount (..), Model (..), Provider (..), ProviderUrl (..), PromptVersion (..)
  , CasesPath (..), Host (..), Port, DataDir (..), Positive, Nonblank
  , InputConfig (..), RuntimeConfig (..), EvalConfig (..), Config (..), ConfigRefusal (..)
  , positiveValue, nonblankValue, portNumber, decodeConfig
  ) where

import Control.Monad (unless, when)
import Data.Aeson (FromJSON (..), ToJSON, withObject, (.:))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Yaml as Yaml
import GHC.Generics (Generic)
import Numeric.Natural (Natural)

newtype Bytes = Bytes Natural deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)
newtype FileCount = FileCount Natural deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)
newtype LineCount = LineCount Natural deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)
newtype ReviewCount = ReviewCount Natural deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)
newtype Microdollars = Microdollars Natural deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)
newtype Seconds = Seconds Natural deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)
newtype Tokens = Tokens Natural deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)
newtype CallCount = CallCount Natural deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)
newtype BugCount = BugCount Natural deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)
newtype AlarmCount = AlarmCount Natural deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)
newtype Model = Model Text deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)
newtype Provider = Provider Text deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)
newtype ProviderUrl = ProviderUrl Text deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)
newtype PromptVersion = PromptVersion Text deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)
newtype CasesPath = CasesPath FilePath deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)
newtype Host = Host Text deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)
newtype Port = Port Natural deriving (Eq, Ord, Show)
newtype DataDir = DataDir FilePath deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)
newtype Positive a = Positive a deriving (Eq, Ord, Show)
newtype Nonblank a = Nonblank a deriving (Eq, Ord, Show)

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
  deriving (Eq, Show, Generic)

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
  deriving (Eq, Show, Generic)

data EvalConfig = EvalConfig
  { casesPath :: Nonblank CasesPath
  , matcherModel :: Nonblank Model
  , matcherPromptVersion :: Nonblank PromptVersion
  , minimumHits :: Positive BugCount
  , maximumFalseAlarms :: AlarmCount
  , timedChangeLines :: Positive LineCount
  , targetMedianSeconds :: Positive Seconds
  }
  deriving (Eq, Show, Generic)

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
  = InvalidConfig Text
  | MissingPrompt
  deriving (Eq, Show)

positiveValue :: Positive a -> a
positiveValue (Positive value) = value

nonblankValue :: Nonblank a -> a
nonblankValue (Nonblank value) = value

portNumber :: Port -> Natural
portNumber (Port number) = number

instance FromJSON a => FromJSON (Positive a) where
  parseJSON value = do
    number <- parseJSON value
    when (number == (0 :: Natural)) (fail "expected a positive number")
    Positive <$> parseJSON value

instance FromJSON a => FromJSON (Nonblank a) where
  parseJSON value = do
    text <- parseJSON value
    when (Text.null (Text.strip text)) (fail "expected a nonblank text")
    Nonblank <$> parseJSON value

instance FromJSON Port where
  parseJSON value = do
    number <- parseJSON value
    unless (number >= 1 && number <= 65535) (fail "expected a port from 1 to 65535")
    pure (Port number)

instance FromJSON InputConfig

instance FromJSON RuntimeConfig

instance FromJSON EvalConfig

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

instance FromJSON Config where
  parseJSON value = flip (withObject "Config") value $ \fields -> do
    case filter (`notElem` configKeys) (map Key.toString (KeyMap.keys fields)) of
      [] -> pure ()
      unknown -> fail ("unknown keys: " <> unwords unknown)
    Config
      <$> fields .: Key.fromString "host"
      <*> fields .: Key.fromString "port"
      <*> fields .: Key.fromString "dataDir"
      <*> parseJSON value
      <*> parseJSON value
      <*> parseJSON value

decodeConfig :: ByteString -> Either ConfigRefusal Config
decodeConfig bytes = first (InvalidConfig . Text.pack . Yaml.prettyPrintParseException) (Yaml.decodeEither' bytes)
