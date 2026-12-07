module Runtime
  ( Prompt (..), SearchPattern (..), ToolCallId (..), ToolName (..), ToolArguments (..), ToolOutput (..)
  , StartContext (..), ToolCall (..), ModelReply (..), ModelMessage (..), Tool (..), ToolRefusal (..), AttemptError (..)
  , CallResult (..), Usage (..), FailureCode (..)
  , queueHasRoom, initialContext, toolAccess, callModel, chatCompletion, reportedCharges, workerFailure
  ) where

import Config
  ( Bytes (..), CallCount (..), Microdollars (..), Model (..), Provider (..), ProviderUrl (..), ReviewCount
  , RuntimeConfig (..), Seconds, Tokens (..), nonblankValue, positiveValue
  )
import Control.Applicative ((<|>))
import Control.Exception (try)
import Control.Monad (unless, when, (>=>))
import Data.Aeson
  ( FromJSON (..), Object, Options (..), ToJSON (..), Value (..), camelTo2, decodeStrict, defaultOptions, encode
  , genericParseJSON, genericToJSON, object, withObject, (.!=), (.:), (.:?), (.=)
  )
import qualified Data.Aeson.Key as Key
import Data.Aeson.Types (Pair, Parser, parseMaybe)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as Lazy
import Data.Containers.ListUtils (nubOrdOn)
import Data.List (find, genericDrop, genericLength, genericTake)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import Data.Text.Encoding.Error (lenientDecode)
import GHC.Generics (Generic)
import Input
  ( Entry (..), EntryKind (..), PatchText (..), SourceIndex, TextFile (..), changedFiles, entries, patchText
  , textFiles
  )
import Keys (Secret, providerAuthorization)
import Network.HTTP.Client
  ( HttpException, Manager, Request (..), RequestBody (..), httpLbs, parseRequest, responseBody, responseStatus
  , responseTimeoutNone
  )
import Network.HTTP.Types (Status, hContentType, methodPost, statusCode, statusIsSuccessful)
import Patch (Change, LineNumber (..), Path (..), PatchFile (..), SourceLine (..), changeNewPath, changeOldPath)
import Report (Finding, reviewsFile)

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

data ModelMessage = Instructions | ReviewInput StartContext | ModelTurn [ToolCall] | ToolResult ToolCallId ToolOutput
  deriving (Eq, Show)

data Tool = ReadLines Path LineNumber LineNumber | Grep SearchPattern | ListFiles Path deriving (Eq, Show)

data ToolRefusal = UnknownTool | MalformedArguments | UnreadableFile | InvalidRange | NotADirectory
  deriving (Eq, Show, Generic)

data AttemptError = ProviderError | UnparseableReply | RejectedByProvider deriving (Eq, Show)

data CallResult
  = Returned (Maybe Microdollars) ModelReply | FailedAttempt AttemptError (Maybe Microdollars) | InterruptedAtDeadline
  deriving (Eq, Show)

data Usage = Usage
  { callsIncludingRetries :: [CallResult]
  , elapsedRunningSeconds :: Seconds
  }
  deriving (Eq, Show)

data FailureCode
  = ServerRestarted | UploadUnreadable | MissingUsage | CostLimit | CallLimit | TimeLimit | ProviderRejected
  deriving (Eq, Show, Generic)

failureWire :: Options
failureWire = defaultOptions {constructorTagModifier = camelTo2 '_'}

instance ToJSON FailureCode where toJSON = genericToJSON failureWire
instance FromJSON FailureCode where parseJSON = genericParseJSON failureWire
instance ToJSON ToolRefusal where toJSON = genericToJSON failureWire

field :: String -> Key.Key
field = Key.fromString

lenient :: ByteString -> Text
lenient = Encoding.decodeUtf8With lenientDecode

queueHasRoom :: RuntimeConfig -> ReviewCount -> ReviewCount -> Bool
queueHasRoom config waitingTotal waitingForOwner =
  waitingTotal < positiveValue config.waitingReviews && waitingForOwner < positiveValue config.waitingReviewsPerUser

estimateTokens :: ByteString -> Tokens
estimateTokens bytes = Tokens ((fromIntegral (ByteString.length bytes) + 3) `div` 4)

renderText :: TextFile -> ByteString
renderText (TextFile (Path path) fileLines) =
  ByteString.concat (header : zipWith numbered [1 :: Int ..] fileLines)
  where
    header = Encoding.encodeUtf8 (Text.pack "=== " <> path <> Text.pack "\n")
    numbered number (SourceLine line) = Char8.pack (show number ++ ": ") <> line <> Char8.pack "\n"

initialContext :: RuntimeConfig -> SourceIndex -> StartContext
initialContext config index = foldl include start eligible
  where
    PatchText patchBytes = patchText index
    listed = [file.change | file <- changedFiles index, not (reviewsFile index file)]
    start = StartContext (patchText index) listed [] [] (estimateTokens patchBytes)
    reviewed = [path | file <- changedFiles index, reviewsFile index file, Just path <- [changeNewPath file.change]]
    eligible = [text | text <- textFiles index, text.path `elem` reviewed]
    include context text =
      let Tokens used = context.tokenCount
          Tokens extra = estimateTokens (renderText text)
       in if Tokens (used + extra) <= positiveValue config.startTokens
            then context {fullTexts = context.fullTexts ++ [text], tokenCount = Tokens (used + extra)}
            else context {omittedPaths = context.omittedPaths ++ [text.path]}

decodeTool :: ToolCall -> Either ToolRefusal Tool
decodeTool (ToolCall _ (ToolName name) (ToolArguments arguments)) = case Text.unpack name of
  "read_lines" -> parsed $ \fields ->
    ReadLines <$> fields .: field "path" <*> fields .: field "start" <*> fields .: field "end"
  "grep" -> parsed (\fields -> Grep . SearchPattern <$> fields .: field "pattern")
  "list_files" -> parsed (\fields -> ListFiles <$> fields .: field "directory")
  _ -> Left UnknownTool
  where
    parsed parser = maybe (Left MalformedArguments) Right $
      decodeStrict (Encoding.encodeUtf8 arguments) >>= parseMaybe (withObject "arguments" parser)

lineItem :: Path -> Integer -> SourceLine -> Value
lineItem path number (SourceLine line) =
  object [field "path" .= path, field "line" .= number, field "text" .= lenient line]

textAt :: SourceIndex -> Path -> Maybe TextFile
textAt index path = find ((== path) . (.path)) (textFiles index)

effectItems :: SourceIndex -> Tool -> (String, [Value])
effectItems index tool = case tool of
  ReadLines path (LineNumber start) (LineNumber end) ->
    let selected = maybe [] (genericTake (end - start + 1) . genericDrop (start - 1) . (.lines)) (textAt index path)
     in ("lines", zipWith (lineItem path) [toInteger start ..] selected)
  Grep (SearchPattern pattern) ->
    let found (SourceLine bytes) = Encoding.encodeUtf8 pattern `ByteString.isInfixOf` bytes
     in ( "matches"
        , [ lineItem text.path number line
          | text <- textFiles index, (number, line) <- zip [1 ..] text.lines, found line
          ]
        )
  ListFiles path ->
    ("entries", [object [field "path" .= child, field "kind" .= kind] | (child, kind) <- children index path])

children :: SourceIndex -> Path -> [(Text, String)]
children index (Path directory) =
  nubOrdOn fst
    [ (prefix <> name, if Text.null nested && entry.kind /= Directory then "file" else "directory")
    | entry <- entries index, entry.kind `notElem` [SymbolicLink, HardLink, OtherSpecial], let Path path = entry.path
    , Just rest <- [Text.stripPrefix prefix path], let (name, nested) = Text.breakOn (Text.pack "/") rest
    , not (Text.null name)
    ]
  where
    prefix = if directory == Text.pack "." then Text.empty else directory <> Text.pack "/"

allowedEffect :: SourceIndex -> Tool -> Either ToolRefusal ToolOutput
allowedEffect index tool = listing (effectItems index tool) <$ case tool of
  ReadLines path (LineNumber start) (LineNumber end) -> do
    text <- maybe (Left UnreadableFile) Right (textAt index path)
    unless (1 <= start && start <= end && start <= genericLength text.lines) (Left InvalidRange)
  Grep (SearchPattern pattern) -> when (Text.null pattern) (Left MalformedArguments)
  ListFiles (Path directory) ->
    let inside (Path path) = Text.isPrefixOf (directory <> Text.pack "/") path
     in unless (directory == Text.pack "." || any (inside . (.path)) (entries index)) (Left NotADirectory)
  where
    listing (name, items) = ToolOutput (Lazy.toStrict (encode (object [field name .= items])))

toolAccess :: RuntimeConfig -> SourceIndex -> ToolCall -> ToolOutput
toolAccess config index call = case decodeTool call of
  Left code -> refusal code
  Right tool -> either refusal (const (bounded (effectItems index tool))) (allowedEffect index tool)
  where
    Bytes limit = positiveValue config.toolOutputBytes
    output = Lazy.toStrict . encode . object
    refusal code = ToolOutput (output [field "error" .= object [field "code" .= code]])
    bounded (name, items) =
      let shell = output [field name .= ([] :: [Value]), field "truncated" .= True]
          overhead = fromIntegral (ByteString.length shell)
          sizes = scanl1 (+) [fromIntegral (Lazy.length (encode item)) + 1 | item <- items]
          kept = map fst (takeWhile ((<= limit - min limit overhead) . snd) (zip items sizes))
          truncated = not (null (drop (length kept) items))
       in ToolOutput (output ((field name .= kept) : [field "truncated" .= True | truncated]))

renderContext :: StartContext -> Text
renderContext context =
  Text.unlines $
    [Text.pack "The patch of the change:", lenient patchBytes]
      ++ [Text.pack "Listed but not reviewed: " <> path | Path path <- mapMaybe changedPath context.listedOnly]
      ++ [Text.pack "Full texts after the change of the changed files that fit:"]
      ++ map (lenient . renderText) context.fullTexts
      ++ [Text.pack "Changed file left out, read it with read_lines: " <> path | Path path <- context.omittedPaths]
  where
    changedPath change = changeNewPath change <|> changeOldPath change
    PatchText patchBytes = context.patch

messageJson :: Prompt -> ModelMessage -> Value
messageJson (Prompt prompt) message = object $ case message of
  Instructions -> [role "system", field "content" .= prompt]
  ReviewInput context -> [role "user", field "content" .= renderContext context]
  ModelTurn calls -> [role "assistant", field "content" .= Null, field "tool_calls" .= map callJson calls]
  ToolResult (ToolCallId callId) (ToolOutput output) ->
    [role "tool", field "tool_call_id" .= callId, field "content" .= lenient output]
  where
    role name = field "role" .= (name :: String)
    callJson (ToolCall (ToolCallId callId) (ToolName name) (ToolArguments arguments)) =
      let function = object [field "name" .= name, field "arguments" .= arguments]
       in object [field "id" .= callId, field "type" .= "function", field "function" .= function]

toolSpecs :: [Value]
toolSpecs =
  map
    spec
    [ ( "read_lines", "Read lines start to end, 1-based and inclusive, of a text file"
      , [("path", "string"), ("start", "integer"), ("end", "integer")]
      )
    , ("grep", "List the lines of all text files that contain the fixed text pattern", [("pattern", "string")])
    , ("list_files", "List the files and folders directly inside a folder; . is the root", [("directory", "string")])
    ]
  where
    spec :: (String, String, [(String, String)]) -> Value
    spec (name, description, parameters) =
      let properties = object [field parameter .= object [field "type" .= kind] | (parameter, kind) <- parameters]
          schema =
            object [field "type" .= "object", field "required" .= map fst parameters, field "properties" .= properties]
          function = object [field "name" .= name, field "description" .= description, field "parameters" .= schema]
       in object [field "type" .= "function", field "function" .= function]

completionRequest :: RuntimeConfig -> Secret -> Model -> [Pair] -> Either AttemptError Request
completionRequest config key (Model model) extra = maybe (Left ProviderError) (Right . prepared) (parseRequest endpoint)
  where
    ProviderUrl url = nonblankValue config.providerUrl
    Provider provider = nonblankValue config.provider
    endpoint = Text.unpack (Text.dropWhileEnd (== '/') url) ++ "/v1/chat/completions"
    pin =
      object
        [ field "only" .= [provider], field "allow_fallbacks" .= False, field "data_collection" .= "deny"
        , field "zdr" .= True
        ]
    usage = object [field "include" .= True]
    body = object ([field "model" .= model, field "provider" .= pin, field "usage" .= usage] ++ extra)
    prepared request =
      request
        { method = methodPost
        , requestHeaders = [providerAuthorization key, (hContentType, Char8.pack "application/json")]
        , requestBody = RequestBodyLBS (encode body)
        , responseTimeout = responseTimeoutNone
        }

providerRequest :: RuntimeConfig -> Secret -> Prompt -> [ModelMessage] -> Either AttemptError Request
providerRequest config key prompt messages =
  completionRequest config key (nonblankValue config.model) $
    [field "messages" .= map (messageJson prompt) messages, field "tools" .= toolSpecs]

replyCost :: Value -> Parser Microdollars
replyCost = withObject "reply" $ \reply -> do
  usage <- reply .: field "usage"
  dollars <- usage .: field "cost" :: Parser Double
  if dollars < 0 then fail "negative cost" else pure (Microdollars (round (dollars * 1000000)))

replyMessage :: Value -> Parser Object
replyMessage = withObject "reply" $ \reply -> do
  choice : _ <- reply .: field "choices"
  choice .: field "message"

modelReply :: Value -> Parser ModelReply
modelReply reply = do
  message <- replyMessage reply
  calls <- message .:? field "tool_calls" .!= []
  if null calls then message .: field "content" >>= answer else ToolCalls <$> traverse toolCall calls
  where
    jsonPart = Text.dropWhileEnd (/= '}') . Text.dropWhile (/= '{')
    answer content = case decodeStrict (Encoding.encodeUtf8 (jsonPart content)) of
      Just value -> Answer <$> withObject "answer" (.: field "findings") value
      Nothing -> fail "the answer is not json"
    toolCall = withObject "tool call" $ \call -> do
      function <- call .: field "function"
      ToolCall
        <$> (ToolCallId <$> call .: field "id")
        <*> (ToolName <$> function .: field "name")
        <*> (ToolArguments <$> function .: field "arguments")

decodeReply :: ByteString -> CallResult
decodeReply bytes = case decodeStrict bytes of
  Nothing -> FailedAttempt UnparseableReply Nothing
  Just reply ->
    let cost = parseMaybe replyCost reply
     in maybe (FailedAttempt UnparseableReply cost) (Returned cost) (parseMaybe modelReply reply)

exchange
  :: Manager -> Either AttemptError Request -> IO (Maybe Status, Either (AttemptError, Maybe Microdollars) ByteString)
exchange _ (Left failure) = pure (Nothing, Left (failure, Nothing))
exchange manager (Right request) = do
  replied <- try (httpLbs request manager)
  pure $ case replied of
    Left (_ :: HttpException) -> (Nothing, Left (ProviderError, Nothing))
    Right response
      | statusIsSuccessful status -> (Just status, Right body)
      | statusCode status `elem` [400 .. 404] -> (Just status, Left (RejectedByProvider, cost))
      | otherwise -> (Just status, Left (ProviderError, cost))
      where
        status = responseStatus response
        body = Lazy.toStrict (responseBody response)
        cost = decodeStrict body >>= parseMaybe replyCost

callModel :: Manager -> Secret -> RuntimeConfig -> Prompt -> [ModelMessage] -> IO (Maybe Status, CallResult)
callModel manager key config prompt messages =
  fmap (either (uncurry FailedAttempt) decodeReply) <$> exchange manager (providerRequest config key prompt messages)

chatCompletion
  :: Manager -> Secret -> RuntimeConfig -> Model -> Prompt -> Text -> IO (Maybe Microdollars, Either AttemptError Text)
chatCompletion manager key config model (Prompt prompt) text = do
  let message role content = object [field "role" .= (role :: String), field "content" .= content]
      messages = [message "system" prompt, message "user" text]
  exchanged <- snd <$> exchange manager (completionRequest config key model [field "messages" .= messages])
  pure $ case exchanged of
    Left (failure, cost) -> (cost, Left failure)
    Right bytes ->
      let reply = decodeStrict bytes
          content = reply >>= parseMaybe (replyMessage >=> (.: field "content"))
       in (reply >>= parseMaybe replyCost, maybe (Left UnparseableReply) Right content)

reportedCharges :: [CallResult] -> [Microdollars]
reportedCharges = mapMaybe $ \result -> case result of
  Returned cost _ -> cost
  FailedAttempt _ cost -> cost
  InterruptedAtDeadline -> Nothing

rejected :: [CallResult] -> Bool
rejected calls = not (null [() | FailedAttempt RejectedByProvider _ <- calls])

spent :: [CallResult] -> Microdollars
spent calls = Microdollars (sum [amount | Microdollars amount <- reportedCharges calls])

callBudgetAllows :: RuntimeConfig -> [CallResult] -> Bool
callBudgetAllows config calls =
  null [() | Returned Nothing _ <- calls] && InterruptedAtDeadline `notElem` calls && not (rejected calls)
    && spent calls < positiveValue config.reviewCostMicrodollars && genericLength calls < callLimit
  where
    CallCount callLimit = positiveValue config.modelCalls

workerFailure :: RuntimeConfig -> Usage -> Bool -> Maybe FailureCode
workerFailure config usage needsAnotherCall
  | usage.elapsedRunningSeconds >= positiveValue config.runningSeconds = Just TimeLimit
  | not (null [() | Returned Nothing _ <- calls]) = Just MissingUsage
  | rejected calls = Just ProviderRejected
  | needsAnotherCall && spent calls >= positiveValue config.reviewCostMicrodollars = Just CostLimit
  | needsAnotherCall && not (callBudgetAllows config calls) = Just CallLimit
  | otherwise = Nothing
  where
    calls = usage.callsIncludingRetries
