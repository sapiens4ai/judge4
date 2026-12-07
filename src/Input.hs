module Input
  ( FileBytes (..), EntryKind (..), Entry (..), TextFile (..), PatchText (..), ArchiveBytes (..), Upload (..)
  , SourceIndex, MultipartPart (..), Submission (..), InputRefusal (..)
  , entries, textFiles, changedFiles, patchText, decodeSubmission, admissible, uploadIndex
  ) where

import Config (Bytes, InputConfig)
import Data.ByteString (ByteString)
import Patch (Path, PatchFile, PatchRefusal, SourceLine)

newtype FileBytes = FileBytes ByteString deriving (Eq, Show)

data EntryKind
  = RegularFile FileBytes
  | Directory
  | SymbolicLink
  | HardLink
  | OtherSpecial
  deriving (Eq, Show)

data Entry = Entry
  { path :: Path
  , kind :: EntryKind
  }
  deriving (Eq, Show)

data TextFile = TextFile
  { path :: Path
  , lines :: [SourceLine]
  }
  deriving (Eq, Show)

newtype PatchText = PatchText ByteString deriving (Eq, Show)

newtype ArchiveBytes = ArchiveBytes ByteString deriving (Eq, Show)

data Upload = Upload
  { archive :: ArchiveBytes
  , patch :: PatchText
  }
  deriving (Eq, Show)

data SourceIndex = SourceIndex [Entry] [TextFile] [PatchFile] PatchText deriving (Eq, Show)

data MultipartPart a = Decoded a | Malformed | Oversized deriving (Eq, Show)

data Submission = Submission
  { source :: MultipartPart [Entry]
  , patch :: MultipartPart [PatchFile]
  , upload :: Maybe Upload
  , requestBytes :: Bytes
  , compressedBytes :: Bytes
  , patchBytes :: Bytes
  }
  deriving (Eq, Show)

data InputRefusal
  = MalformedUpload
  | UnsafeArchive
  | InvalidPatch PatchRefusal
  | DuplicateChangePath
  | RenameSourceRemains
  | PatchSourceMismatch
  | OverLimit
  deriving (Eq, Show)

entries :: SourceIndex -> [Entry]

textFiles :: SourceIndex -> [TextFile]

changedFiles :: SourceIndex -> [PatchFile]

patchText :: SourceIndex -> PatchText

decodeSubmission :: InputConfig -> Bytes -> Maybe ByteString -> Maybe ByteString -> Submission

gitTextFile :: FileBytes -> Bool

fileLines :: FileBytes -> [SourceLine]

archiveSafe :: [Entry] -> Either InputRefusal ()

patchImage :: [Entry] -> PatchFile -> Either InputRefusal ()

uncheckedImage :: [Entry] -> PatchFile -> Bool

validPatch :: [Entry] -> [PatchFile] -> Either InputRefusal ()

withinLimits :: InputConfig -> Submission -> Either InputRefusal ()

admissible :: InputConfig -> Submission -> Either InputRefusal ()

uploadIndex :: InputConfig -> Upload -> Either InputRefusal SourceIndex
