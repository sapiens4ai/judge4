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
import Input (SourceIndex)
import Patch (LineNumber, Path, PatchFile)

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
  parseJSON = withObject "lines" $ \fields -> Lines <$> fields .: Key.fromString "start" <*> fields .: Key.fromString "end"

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
findingReference = undefined

referenceFile :: SourceIndex -> Path -> Bool
referenceFile = undefined

validReference :: SourceIndex -> Reference -> Either DropReason Reference
validReference = undefined

validFinding :: SourceIndex -> Finding -> Either DroppedFinding Finding
validFinding = undefined

serverPartition :: SourceIndex -> [Finding] -> ([Finding], [DroppedFinding])
serverPartition = undefined

reviewsFile :: SourceIndex -> PatchFile -> Bool
reviewsFile = undefined

nothingToReview :: SourceIndex -> Bool
nothingToReview = undefined

completedOutcome :: SourceIndex -> [Finding] -> Report
completedOutcome = undefined
