module Patch
  ( Path (..), SourceLine (..), LineNumber (..), SimilarityPercent, FileMode (..), Change (..), DiffLine (..)
  , HunkRange (..), Hunk (..), TextHeaders (..), PatchBody (..), PatchFile (..), PatchRefusal (..)
  , decodePatch, validPath, changeOldPath, changeNewPath, patchFileHunks, patchFileChangedLines, linkChange
  , validHeaders, validHunk, validPositions, validTextChange, removedLine
  ) where

import Config (LineCount)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Numeric.Natural (Natural)

newtype Path = Path Text deriving (Eq, Ord, Show)

newtype SourceLine = SourceLine ByteString deriving (Eq, Show)

newtype LineNumber = LineNumber Natural deriving (Eq, Ord, Show)

newtype SimilarityPercent = SimilarityPercent Natural deriving (Eq, Ord, Show)

data FileMode = RegularMode | ExecutableMode | SymbolicLinkMode | GitlinkMode deriving (Eq, Show)

data Change
  = Add Path
  | Delete Path
  | Rename Path Path
  | Modify Path
  deriving (Eq, Show)

data DiffLine
  = Context SourceLine
  | Added SourceLine
  | Removed SourceLine
  deriving (Eq, Show)

data HunkRange = HunkRange
  { startLine :: LineNumber
  , count :: LineCount
  }
  deriving (Eq, Show)

data Hunk = Hunk
  { oldRange :: HunkRange
  , newRange :: HunkRange
  , body :: [DiffLine]
  }
  deriving (Eq, Show)

data TextHeaders = TextHeaders
  { oldPath :: Maybe Path
  , newPath :: Maybe Path
  }
  deriving (Eq, Show)

data PatchBody
  = HeadersOnly
  | Binary
  | Unified TextHeaders Hunk [Hunk]
  deriving (Eq, Show)

data PatchFile = PatchFile
  { gitOldPath :: Path
  , gitNewPath :: Path
  , change :: Change
  , similarity :: Maybe SimilarityPercent
  , oldMode :: Maybe FileMode
  , newMode :: Maybe FileMode
  , body :: PatchBody
  }
  deriving (Eq, Show)

data PatchRefusal
  = MalformedPatch
  | InvalidHeaders
  | InvalidHunk
  | InvalidPositions
  | InvalidTextChange
  deriving (Eq, Show)

decodePatch :: ByteString -> Either PatchRefusal [PatchFile]

validPath :: Path -> Bool

changeOldPath :: Change -> Maybe Path

changeNewPath :: Change -> Maybe Path

patchFileHunks :: PatchFile -> [Hunk]

hunkOldLines :: Hunk -> [SourceLine]

hunkNewLines :: Hunk -> [SourceLine]

hunkChangedLines :: Hunk -> LineCount

patchFileChangedLines :: PatchFile -> LineCount

hunkRangeOffset :: HunkRange -> LineCount

linkChange :: PatchFile -> Bool

validHeaders :: PatchFile -> Either PatchRefusal ()

validHunk :: Hunk -> Either PatchRefusal ()

validPositions :: [Hunk] -> Either PatchRefusal ()

validTextChange :: PatchFile -> [SourceLine] -> Either PatchRefusal ()

removedLine :: PatchFile -> LineNumber -> Bool
