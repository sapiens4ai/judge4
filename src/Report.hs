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

referenceFile :: SourceIndex -> Path -> Bool

validReference :: SourceIndex -> Reference -> Either DropReason Reference

validFinding :: SourceIndex -> Finding -> Either DroppedFinding Finding

serverPartition :: SourceIndex -> [Finding] -> ([Finding], [DroppedFinding])

reviewsFile :: SourceIndex -> PatchFile -> Bool

nothingToReview :: SourceIndex -> Bool

completedOutcome :: SourceIndex -> [Finding] -> Report
