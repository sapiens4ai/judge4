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
entries = undefined

textFiles :: SourceIndex -> [TextFile]
textFiles = undefined

changedFiles :: SourceIndex -> [PatchFile]
changedFiles = undefined

patchText :: SourceIndex -> PatchText
patchText = undefined

decodeSubmission :: InputConfig -> Bytes -> Maybe ByteString -> Maybe ByteString -> Submission
decodeSubmission = undefined

gitTextFile :: FileBytes -> Bool
gitTextFile = undefined

fileLines :: FileBytes -> [SourceLine]
fileLines = undefined

archiveSafe :: [Entry] -> Either InputRefusal ()
archiveSafe = undefined

patchImage :: [Entry] -> PatchFile -> Either InputRefusal ()
patchImage = undefined

uncheckedImage :: [Entry] -> PatchFile -> Bool
uncheckedImage = undefined

validPatch :: [Entry] -> [PatchFile] -> Either InputRefusal ()
validPatch = undefined

withinLimits :: InputConfig -> Submission -> Either InputRefusal ()
withinLimits = undefined

admissible :: InputConfig -> Submission -> Either InputRefusal ()
admissible = undefined

uploadIndex :: InputConfig -> Upload -> Either InputRefusal SourceIndex
uploadIndex = undefined
