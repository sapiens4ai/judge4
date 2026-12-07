module Config
  ( Bytes (..), FileCount (..), LineCount (..), ReviewCount (..), Microdollars (..), Seconds (..), Tokens (..)
  , CallCount (..), BugCount (..), AlarmCount (..), Model (..), Provider (..), ProviderUrl (..), PromptVersion (..)
  , CasesPath (..), Host (..), Port, DataDir (..), Positive, Nonblank, ConfigKey (..)
  , InputConfig (..), RuntimeConfig (..), EvalConfig (..), Config (..), ConfigRefusal (..)
  , positiveValue, nonblankValue, portNumber, decodeConfig
  ) where

import Data.ByteString (ByteString)
import Data.Text (Text)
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

nonblankValue :: Nonblank a -> a

portNumber :: Port -> Natural

decodeConfig :: ByteString -> Either ConfigRefusal Config
