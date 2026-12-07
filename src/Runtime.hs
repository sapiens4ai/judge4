module Runtime
  ( Prompt (..), SearchPattern (..), ToolCallId (..), ToolName (..), ToolArguments (..), ToolOutput (..), StartContext (..)
  , ToolCall (..), ModelReply (..), ModelMessage (..), Tool (..), ToolRefusal (..), AttemptError (..)
  , CallResult (..), Usage (..), FailureCode (..)
  , queueHasRoom, initialContext, toolAccess, callModel, chatCompletion, reportedCharges, workerFailure
  ) where

import Config (Microdollars, Model, ReviewCount, RuntimeConfig (..), Seconds, Tokens, positiveValue)
import Data.Aeson (FromJSON (..), Options (..), ToJSON (..), camelTo2, defaultOptions, genericParseJSON, genericToJSON)
import Data.ByteString (ByteString)
import Data.Text (Text)
import GHC.Generics (Generic)
import Input (PatchText, SourceIndex, TextFile)
import Keys (Secret)
import Network.HTTP.Client (Manager, Request)
import Patch (Change, LineNumber, Path)
import Report (Finding)

newtype Prompt = Prompt Text deriving (Eq, Show)

newtype SearchPattern = SearchPattern Text deriving (Eq, Show)

newtype ToolCallId = ToolCallId Text deriving (Eq, Show)

newtype ToolName = ToolName Text deriving (Eq, Show)

newtype ToolArguments = ToolArguments Text deriving (Eq, Show)

newtype ToolOutput = ToolOutput ByteString deriving (Eq, Show)

data StartContext = StartContext
  { patch :: PatchText
  , listedOnly :: [Change]
  , fullTexts :: [TextFile]
  , omittedPaths :: [Path]
  , tokenCount :: Tokens
  }
  deriving (Eq, Show)

data ToolCall = ToolCall ToolCallId ToolName ToolArguments deriving (Eq, Show)

data ModelReply = ToolCalls [ToolCall] | Answer [Finding] deriving (Eq, Show)

data ModelMessage
  = Instructions
  | ReviewInput StartContext
  | ModelTurn [ToolCall]
  | ToolResult ToolCallId ToolOutput
  deriving (Eq, Show)

data Tool
  = ReadLines Path LineNumber LineNumber
  | Grep SearchPattern
  | ListFiles Path
  deriving (Eq, Show)

data ToolRefusal
  = UnknownTool
  | MalformedArguments
  | UnreadableFile
  | InvalidRange
  | NotADirectory
  deriving (Eq, Show)

data AttemptError = ProviderError | UnparseableReply deriving (Eq, Show)

data CallResult
  = Returned (Maybe Microdollars) ModelReply
  | FailedAttempt AttemptError (Maybe Microdollars)
  | InterruptedAtDeadline
  deriving (Eq, Show)

data Usage = Usage
  { callsIncludingRetries :: [CallResult]
  , elapsedRunningSeconds :: Seconds
  }
  deriving (Eq, Show)

data FailureCode = ServerRestarted | UploadUnreadable | MissingUsage | CostLimit | CallLimit | TimeLimit
  deriving (Eq, Show, Generic)

failureWire :: Options
failureWire = defaultOptions {constructorTagModifier = camelTo2 '_'}

instance ToJSON FailureCode where toJSON = genericToJSON failureWire
instance FromJSON FailureCode where parseJSON = genericParseJSON failureWire

queueHasRoom :: RuntimeConfig -> ReviewCount -> ReviewCount -> Bool
queueHasRoom config waitingTotal waitingForOwner =
  waitingTotal < positiveValue config.waitingReviews && waitingForOwner < positiveValue config.waitingReviewsPerUser

estimateTokens :: ByteString -> Tokens
estimateTokens = undefined

initialContext :: RuntimeConfig -> SourceIndex -> StartContext
initialContext = undefined

decodeTool :: ToolCall -> Either ToolRefusal Tool
decodeTool = undefined

allowedEffect :: SourceIndex -> Tool -> Either ToolRefusal ToolOutput
allowedEffect = undefined

toolAccess :: RuntimeConfig -> SourceIndex -> ToolCall -> ToolOutput
toolAccess = undefined

providerRequest :: RuntimeConfig -> Secret -> Prompt -> [ModelMessage] -> Either AttemptError Request
providerRequest = undefined

decodeReply :: ByteString -> CallResult
decodeReply = undefined

callModel :: Manager -> Secret -> RuntimeConfig -> Prompt -> [ModelMessage] -> IO CallResult
callModel = undefined

chatCompletion :: Manager -> Secret -> RuntimeConfig -> Model -> Prompt -> Text -> IO (Maybe Microdollars, Either AttemptError Text)
chatCompletion = undefined

reportedCharges :: [CallResult] -> [Microdollars]
reportedCharges = undefined

callBudgetAllows :: RuntimeConfig -> [CallResult] -> Bool
callBudgetAllows = undefined

workerFailure :: RuntimeConfig -> Usage -> Bool -> Maybe FailureCode
workerFailure = undefined
