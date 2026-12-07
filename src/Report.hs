module Report
  ( Title (..), Explanation (..), Lines (..), Reference (..), Evidence (..), Finding (..), DropReason (..)
  , DroppedFinding (..), Outcome (..), Report (..)
  , reviewsFile, nothingToReview, completedOutcome
  ) where

import Data.Text (Text)
import Input (SourceIndex)
import Patch (LineNumber, Path, PatchFile)

newtype Title = Title Text deriving (Eq, Show)

newtype Explanation = Explanation Text deriving (Eq, Show)

data Lines = Lines
  { startLine :: LineNumber
  , endLine :: LineNumber
  }
  deriving (Eq, Show)

data Reference = Reference
  { file :: Path
  , lines :: Lines
  }
  deriving (Eq, Show)

data Evidence = Evidence
  { references :: [Reference]
  , causalPath :: Explanation
  , missingSafeguard :: Maybe Explanation
  }
  deriving (Eq, Show)

data Finding = Finding
  { file :: Path
  , lines :: Lines
  , title :: Title
  , description :: Explanation
  , evidence :: Evidence
  }
  deriving (Eq, Show)

data DropReason = InvalidFile | InvalidRange deriving (Eq, Show)

data DroppedFinding = DroppedFinding
  { finding :: Finding
  , reference :: Reference
  , reason :: DropReason
  }
  deriving (Eq, Show)

data Outcome = Approve | RequestChanges | NothingToReview deriving (Eq, Show)

data Report = Report
  { findings :: [Finding]
  , droppedFindings :: [DroppedFinding]
  , outcome :: Outcome
  }
  deriving (Eq, Show)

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
