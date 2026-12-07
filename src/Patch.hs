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
decodePatch = undefined

validPath :: Path -> Bool
validPath = undefined

changeOldPath :: Change -> Maybe Path
changeOldPath = undefined

changeNewPath :: Change -> Maybe Path
changeNewPath = undefined

patchFileHunks :: PatchFile -> [Hunk]
patchFileHunks = undefined

hunkOldLines :: Hunk -> [SourceLine]
hunkOldLines = undefined

hunkNewLines :: Hunk -> [SourceLine]
hunkNewLines = undefined

hunkChangedLines :: Hunk -> LineCount
hunkChangedLines = undefined

patchFileChangedLines :: PatchFile -> LineCount
patchFileChangedLines = undefined

hunkRangeOffset :: HunkRange -> LineCount
hunkRangeOffset = undefined

linkChange :: PatchFile -> Bool
linkChange = undefined

validHeaders :: PatchFile -> Either PatchRefusal ()
validHeaders = undefined

validHunk :: Hunk -> Either PatchRefusal ()
validHunk = undefined

validPositions :: [Hunk] -> Either PatchRefusal ()
validPositions = undefined

validTextChange :: PatchFile -> [SourceLine] -> Either PatchRefusal ()
validTextChange = undefined

removedLine :: PatchFile -> LineNumber -> Bool
removedLine = undefined
