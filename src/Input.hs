module Input
  ( FileBytes (..), EntryKind (..), Entry (..), TextFile (..), PatchText (..), ArchiveBytes (..), Upload (..)
  , SourceIndex, MultipartPart (..), Submission (..), InputRefusal (..)
  , entries, textFiles, changedFiles, patchText, decodeSubmission, admissible, uploadIndex
  ) where

import qualified Codec.Archive.Tar as Tar
import qualified Codec.Archive.Tar.Entry as TarEntry
import qualified Codec.Compression.Zlib.Internal as Zlib
import Config (Bytes (..), FileCount (..), InputConfig, LineCount (..), positiveValue)
import qualified Config
import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as Lazy
import Data.Foldable (traverse_)
import Data.List (genericLength, inits)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import Numeric.Natural (Natural)
import Patch
  ( Change (..), Path (..), PatchBody (..), PatchFile (..), PatchRefusal, SourceLine (..), changeNewPath, changeOldPath
  , decodePatch, linkChange, patchFileChangedLines, patchFileHunks, validHeaders, validHunk, validPath, validPositions
  , validTextChange
  )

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

data SourceIndex = SourceIndex [Entry] [PatchFile] PatchText deriving (Eq, Show)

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
entries (SourceIndex sourceEntries _ _) = sourceEntries

textFiles :: SourceIndex -> [TextFile]
textFiles index =
  [TextFile filePath (fileLines bytes) | Entry filePath (RegularFile bytes) <- entries index, gitTextFile bytes]

changedFiles :: SourceIndex -> [PatchFile]
changedFiles (SourceIndex _ files _) = files

patchText :: SourceIndex -> PatchText
patchText (SourceIndex _ _ text) = text

slash :: Text.Text
slash = Text.singleton '/'

byteCount :: ByteString -> Natural
byteCount = fromIntegral . ByteString.length

decodeSubmission :: InputConfig -> Bytes -> Maybe ByteString -> Maybe ByteString -> Submission
decodeSubmission config requestSize sourcePart patchPart =
  Submission
    { source = maybe Malformed (archiveEntries config) sourcePart
    , patch = maybe Malformed patchFiles patchPart
    , upload = Upload <$> (ArchiveBytes <$> sourcePart) <*> (PatchText <$> patchPart)
    , requestBytes = requestSize
    , compressedBytes = Bytes (maybe 0 byteCount sourcePart)
    , patchBytes = Bytes (maybe 0 byteCount patchPart)
    }
  where
    patchFiles bytes
      | Bytes (byteCount bytes) > positiveValue config.patchBytes = Oversized
      | otherwise = either (const Malformed) Decoded (decodePatch bytes)

archiveEntries :: InputConfig -> ByteString -> MultipartPart [Entry]
archiveEntries config compressed
  | Bytes (byteCount compressed) > positiveValue config.compressedBytes = Oversized
  | otherwise = case inflate tarBudget compressed of
      Decoded tarBytes ->
        Tar.foldEntries addEntry (Decoded []) (const Malformed) (Tar.decodeLongNames (Tar.read tarBytes))
      Malformed -> Malformed
      Oversized -> Oversized
  where
    Bytes unpacked = positiveValue config.unpackedBytes
    FileCount files = positiveValue config.archiveFiles
    tarBudget = unpacked + 4096 * files + 1048576
    addEntry entry (Decoded later) = Decoded (maybe later (: later) (archiveEntry entry >>= kept))
    addEntry _ failed = failed
    kept entry@(Entry (Path text) _) = if Text.pack ".git" `elem` Text.splitOn slash text then Nothing else Just entry

inflate :: Natural -> ByteString -> MultipartPart Lazy.ByteString
inflate budget compressed = collect 0 [] chunks
  where
    chunks =
      Zlib.foldDecompressStreamWithInput
        (\chunk rest -> Just chunk : rest)
        (\leftover -> [Nothing | not (Lazy.null leftover)])
        (const [Nothing]) (Zlib.decompressST Zlib.gzipFormat Zlib.defaultDecompressParams) (Lazy.fromStrict compressed)
    collect _ collected [] = Decoded (Lazy.fromChunks (reverse collected))
    collect _ _ (Nothing : _) = Malformed
    collect size collected (Just chunk : rest)
      | size + byteCount chunk > budget = Oversized
      | otherwise = collect (size + byteCount chunk) (chunk : collected) rest

archiveEntry :: TarEntry.GenEntry Lazy.ByteString FilePath FilePath -> Maybe Entry
archiveEntry entry = case TarEntry.entryContent entry of
  TarEntry.NormalFile bytes _ -> Just (Entry wirePath (RegularFile (FileBytes (Lazy.toStrict bytes))))
  TarEntry.Directory
    | directoryText `elem` map Text.pack ["", "."] -> Nothing
    | otherwise -> Just (Entry (Path directoryText) Directory)
  TarEntry.SymbolicLink _ -> Just (Entry wirePath SymbolicLink)
  TarEntry.HardLink _ -> Just (Entry wirePath HardLink)
  TarEntry.OtherEntryType code _ _ | code `elem` "gx" -> Nothing
  _ -> Just (Entry wirePath OtherSpecial)
  where
    wireName = TarEntry.entryTarPath entry
    decodedName = either (const (Text.pack wireName)) id (Encoding.decodeUtf8' (Char8.pack wireName))
    wireText = fromMaybe decodedName (Text.stripPrefix (Text.pack "./") decodedName)
    directoryText = fromMaybe wireText (Text.stripSuffix slash wireText)
    wirePath = Path wireText

gitTextFile :: FileBytes -> Bool
gitTextFile (FileBytes bytes) = ByteString.notElem 0 (ByteString.take 8000 bytes)

fileLines :: FileBytes -> [SourceLine]
fileLines (FileBytes bytes) = map SourceLine (Char8.lines bytes)

archiveSafe :: [Entry] -> Either InputRefusal ()
archiveSafe sourceEntries
  | all safe sourceEntries && Map.size kinds == length sourceEntries = Right ()
  | otherwise = Left UnsafeArchive
  where
    kinds = Map.fromList [(entry.path, entry.kind) | entry <- sourceEntries]
    safe entry = validPath entry.path && entry.kind /= OtherSpecial && all directoryOrAbsent (ancestors entry.path)
    directoryOrAbsent parent = maybe True (== Directory) (Map.lookup parent kinds)
    ancestors (Path text) =
      let components = Text.splitOn slash text
       in [ Path (Text.intercalate slash prefix)
          | prefix <- drop 1 (inits components), length prefix < length components
          ]

regularAt :: [Entry] -> Path -> Maybe FileBytes
regularAt sourceEntries target =
  listToMaybe [bytes | Entry filePath (RegularFile bytes) <- sourceEntries, filePath == target]

patchImage :: [Entry] -> PatchFile -> Either InputRefusal ()
patchImage sourceEntries file = case (changeOldPath file.change, changeNewPath file.change) of
  (Just source, Nothing)
    | isJust (regularAt sourceEntries source) -> Left PatchSourceMismatch
    | otherwise -> matchingSource []
  (_, target) -> maybe (Left PatchSourceMismatch) compatible (target >>= regularAt sourceEntries)
  where
    matchingSource sourceLines = first (const PatchSourceMismatch) (validTextChange file sourceLines)
    compatible bytes
      | not (gitTextFile bytes) = unless (null (patchFileHunks file)) (Left PatchSourceMismatch)
      | file.body == Binary = unless (isJust (changeOldPath file.change)) (Left PatchSourceMismatch)
      | otherwise = matchingSource (fileLines bytes)

uncheckedImage :: [Entry] -> PatchFile -> Bool
uncheckedImage sourceEntries file = linkChange file || (headerOnlyRename && any specialDestination sourceEntries)
  where
    headerOnlyRename =
      file.change == Rename file.gitOldPath file.gitNewPath && isNothing file.oldMode && isNothing file.newMode
    specialDestination entry = entry.path == file.gitNewPath && entry.kind `elem` [SymbolicLink, Directory]

validPatch :: [Entry] -> [PatchFile] -> Either InputRefusal ()
validPatch sourceEntries files = do
  traverse_ structure files
  unless (distinct oldPaths && distinct newPaths) (Left DuplicateChangePath)
  unless (all renameSourceGone checked) (Left RenameSourceRemains)
  traverse_ (patchImage sourceEntries) checked
  where
    structure file =
      first InvalidPatch $
        validHeaders file >> traverse_ validHunk (patchFileHunks file) >> validPositions (patchFileHunks file)
    checked = filter (not . uncheckedImage sourceEntries) files
    oldPaths = mapMaybe (changeOldPath . (.change)) files
    newPaths = mapMaybe (changeNewPath . (.change)) files
    distinct paths = Set.size (Set.fromList paths) == length paths
    renameSourceGone file = case file.change of
      Rename source _ -> source `elem` newPaths || isNothing (regularAt sourceEntries source)
      _ -> True

withinLimits :: InputConfig -> Submission -> Either InputRefusal ()
withinLimits config submission
  | envelope && archive submission.source && change submission.patch = Right ()
  | otherwise = Left OverLimit
  where
    envelope =
      submission.requestBytes <= positiveValue config.requestBytes
        && submission.patchBytes <= positiveValue config.patchBytes
        && submission.compressedBytes <= positiveValue config.compressedBytes
    archive (Decoded sourceEntries) =
      let sizes = [byteCount bytes | Entry _ (RegularFile (FileBytes bytes)) <- sourceEntries]
       in FileCount (genericLength sizes) <= positiveValue config.archiveFiles
            && Bytes (sum sizes) <= positiveValue config.unpackedBytes
            && all ((<= positiveValue config.perFileBytes) . Bytes) sizes
    archive other = other == Malformed
    change (Decoded files) =
      LineCount (sum [size | LineCount size <- map patchFileChangedLines files]) <= positiveValue config.changedLines
        && FileCount (genericLength files) <= positiveValue config.changedFiles
    change other = other == Malformed

admissible :: InputConfig -> Submission -> Either InputRefusal ()
admissible config submission = do
  withinLimits config submission
  case (submission.source, submission.patch) of
    (Decoded sourceEntries, Decoded files) -> archiveSafe sourceEntries >> validPatch sourceEntries files
    _ -> Left MalformedUpload

uploadIndex :: InputConfig -> Upload -> Either InputRefusal SourceIndex
uploadIndex config (Upload (ArchiveBytes storedArchive) (PatchText storedPatch)) =
  case decodeSubmission config requestSize (Just storedArchive) (Just storedPatch) of
    Submission {source = Decoded sourceEntries, patch = Decoded files} ->
      Right (SourceIndex sourceEntries files (PatchText storedPatch))
    _ -> Left MalformedUpload
  where
    requestSize = Bytes (byteCount storedArchive + byteCount storedPatch)
