module Report
  ( Title (..), Explanation (..), Lines (..), Reference (..), Evidence (..), Finding (..), DropReason (..)
  , DroppedFinding (..), Outcome (..), Report (..)
  , reviewsFile, nothingToReview, completedOutcome
  ) where

import Data.Aeson (FromJSON (..), Options (..), ToJSON (..), camelTo2, defaultOptions, genericParseJSON, genericToJSON)
import Data.Aeson.Types (object, withObject, (.:), (.=))
import qualified Data.Aeson.Key as Key
import Data.Text (Text)
import GHC.Generics (Generic)
import Config (LineCount (..))
import Data.Either (lefts, rights)
import Data.List (genericLength)
import Input (SourceIndex, TextFile (..), changedFiles, textFiles)
import Patch
  ( Change (..), LineNumber (..), Path, PatchBody (..), PatchFile (..), changeNewPath, linkChange, patchFileChangedLines
  , removedLine
  )

newtype Title = Title Text deriving (Eq, Show) deriving newtype (FromJSON, ToJSON)

newtype Explanation = Explanation Text deriving (Eq, Show) deriving newtype (FromJSON, ToJSON)

data Lines = Lines
  { startLine :: LineNumber
  , endLine :: LineNumber
  }
  deriving (Eq, Show)

data Reference = Reference
  { file :: Path
  , lines :: Lines
  }
  deriving (Eq, Show, Generic)

data Evidence = Evidence
  { references :: [Reference]
  , causalPath :: Explanation
  , missingSafeguard :: Maybe Explanation
  }
  deriving (Eq, Show, Generic)

data Finding = Finding
  { file :: Path
  , lines :: Lines
  , title :: Title
  , description :: Explanation
  , evidence :: Evidence
  }
  deriving (Eq, Show, Generic)

data DropReason = InvalidFile | InvalidRange deriving (Eq, Show, Generic)

data DroppedFinding = DroppedFinding
  { finding :: Finding
  , reference :: Reference
  , reason :: DropReason
  }
  deriving (Eq, Show, Generic)

data Outcome = Approve | RequestChanges | NothingToReview deriving (Eq, Show, Generic)

data Report = Report
  { findings :: [Finding]
  , droppedFindings :: [DroppedFinding]
  , outcome :: Outcome
  }
  deriving (Eq, Show, Generic)

wire :: Options
wire = defaultOptions {fieldLabelModifier = camelTo2 '_', constructorTagModifier = camelTo2 '_'}

instance ToJSON Lines where
  toJSON range = object [Key.fromString "start" .= range.startLine, Key.fromString "end" .= range.endLine]

instance FromJSON Lines where
  parseJSON = withObject "lines" $ \fields ->
    Lines <$> fields .: Key.fromString "start" <*> fields .: Key.fromString "end"

instance ToJSON Reference where toJSON = genericToJSON wire
instance FromJSON Reference where parseJSON = genericParseJSON wire
instance ToJSON Evidence where toJSON = genericToJSON wire
instance FromJSON Evidence where parseJSON = genericParseJSON wire
instance ToJSON Finding where toJSON = genericToJSON wire
instance FromJSON Finding where parseJSON = genericParseJSON wire
instance ToJSON DropReason where toJSON = genericToJSON wire
instance FromJSON DropReason where parseJSON = genericParseJSON wire
instance ToJSON DroppedFinding where toJSON = genericToJSON wire
instance FromJSON DroppedFinding where parseJSON = genericParseJSON wire
instance ToJSON Outcome where toJSON = genericToJSON wire
instance FromJSON Outcome where parseJSON = genericParseJSON wire
instance ToJSON Report where toJSON = genericToJSON wire
instance FromJSON Report where parseJSON = genericParseJSON wire

findingReference :: Finding -> Reference
findingReference finding = Reference finding.file finding.lines

deletedAt :: SourceIndex -> Path -> [PatchFile]
deletedAt index path = [file | file <- changedFiles index, not (linkChange file), file.change == Delete path]

referenceFile :: SourceIndex -> Path -> Bool
referenceFile index path = any ((== path) . (.path)) (textFiles index) || not (null (deletedAt index path))

validReference :: SourceIndex -> Reference -> Either DropReason Reference
validReference index reference
  | not (referenceFile index reference.file) = Left InvalidFile
  | ordered && (surviving || deleted) = Right reference
  | otherwise = Left InvalidRange
  where
    Lines start end = reference.lines
    ordered = LineNumber 0 < start && start <= end
    LineNumber endNumber = end
    surviving = any (\text -> text.path == reference.file && endNumber <= genericLength text.lines) (textFiles index)
    LineNumber startNumber = start
    removedRange file = all (removedLine file . LineNumber) [startNumber .. endNumber]
    deleted = any removedRange (deletedAt index reference.file)

validFinding :: SourceIndex -> Finding -> Either DroppedFinding Finding
validFinding index finding = case invalid of
  (reference, reason) : _ -> Left (DroppedFinding finding reference reason)
  [] -> Right finding
  where
    references = findingReference finding : finding.evidence.references
    invalid = [(reference, reason) | reference <- references, Left reason <- [validReference index reference]]

serverPartition :: SourceIndex -> [Finding] -> ([Finding], [DroppedFinding])
serverPartition index candidates = (rights checked, lefts checked)
  where
    checked = map (validFinding index) candidates

reviewsFile :: SourceIndex -> PatchFile -> Bool
reviewsFile index file = not (linkChange file) && file.body /= Binary && textImage && not modeOnly
  where
    modeOnly = file.change == Modify file.gitNewPath && file.body == HeadersOnly
    textImage = maybe True (\path -> any ((== path) . (.path)) (textFiles index)) (changeNewPath file.change)

nothingToReview :: SourceIndex -> Bool
nothingToReview index = all untouched (filter (reviewsFile index) (changedFiles index))
  where
    untouched file = patchFileChangedLines file == LineCount 0 && not (isRename file.change)
    isRename change = case change of
      Rename _ _ -> True
      _ -> False

completedOutcome :: SourceIndex -> [Finding] -> Report
completedOutcome index candidates = Report kept dropped outcome
  where
    (kept, dropped) = serverPartition index candidates
    outcome
      | not (null kept) = RequestChanges
      | nothingToReview index = NothingToReview
      | otherwise = Approve
