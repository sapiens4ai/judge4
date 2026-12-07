module Patch
  ( Path (..), SourceLine (..), LineNumber (..), SimilarityPercent, FileMode (..), Change (..), DiffLine (..)
  , HunkRange (..), Hunk (..), TextHeaders (..), PatchBody (..), PatchFile (..), PatchRefusal (..)
  , decodePatch, validPath, changeOldPath, changeNewPath, patchFileHunks, patchFileChangedLines, linkChange
  , validHeaders, validHunk, validPositions, validTextChange, removedLine
  ) where

import Config (LineCount (..))
import Control.Applicative ((<|>))
import Control.Monad (join, unless, (>=>))
import Data.Aeson (FromJSON, ToJSON)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import Data.Char (chr, digitToInt, isOctDigit)
import Data.List (find, genericLength)
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import Numeric.Natural (Natural)

newtype Path = Path Text deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)

newtype SourceLine = SourceLine ByteString deriving (Eq, Show)

newtype LineNumber = LineNumber Natural deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)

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

malformed :: Maybe a -> Either PatchRefusal a
malformed = maybe (Left MalformedPatch) Right

after :: String -> ByteString -> Maybe ByteString
after prefix = ByteString.stripPrefix (Char8.pack prefix)

decodePatch :: ByteString -> Either PatchRefusal [PatchFile]
decodePatch bytes
  | ByteString.null bytes = Left MalformedPatch
  | otherwise = patchFiles (Char8.lines bytes)

patchFiles :: [ByteString] -> Either PatchRefusal [PatchFile]
patchFiles [] = Right []
patchFiles (line : rest) = do
  gitLine <- malformed (after "diff --git " line)
  let (section, next) = break (isJust . after "diff --git ") rest
  (:) <$> patchFile gitLine section <*> patchFiles next

patchFile :: ByteString -> [ByteString] -> Either PatchRefusal PatchFile
patchFile gitLine section = do
  let bodyStarts = ["--- ", "+++ ", "@@", "Binary files ", "GIT binary patch"]
      (headerLines, bodyLines) = break (startsWithAny bodyStarts) section
      parsed :: (ByteString -> Maybe a) -> String -> Either PatchRefusal (Maybe a)
      parsed parse prefix = case mapMaybe (after prefix) headerLines of
        [] -> Right Nothing
        [value] -> Just <$> malformed (parse value)
        _ -> Left MalformedPatch
  unless (all (startsWithAny extendedHeaders) headerLines) (Left MalformedPatch)
  oldModeLine <- parsed fileMode "old mode "
  newModeLine <- parsed fileMode "new mode "
  deletedMode <- parsed fileMode "deleted file mode "
  newFileMode <- parsed fileMode "new file mode "
  renameFrom <- parsed (prefixedPath "") "rename from "
  renameTo <- parsed (prefixedPath "") "rename to "
  similarityLine <- parsed similarityPercent "similarity index "
  indexMode <- join <$> parsed indexLine "index "
  (oldGit, newGit) <- gitPaths gitLine ((,) <$> renameFrom <*> renameTo)
  fileChange <- case (newFileMode, deletedMode, renameFrom, renameTo) of
    (Just _, Nothing, Nothing, Nothing) -> Right (Add newGit)
    (Nothing, Just _, Nothing, Nothing) -> Right (Delete oldGit)
    (Nothing, Nothing, Just source, Just target) -> Right (Rename source target)
    (Nothing, Nothing, Nothing, Nothing) -> Right (Modify newGit)
    _ -> Left MalformedPatch
  PatchFile oldGit newGit fileChange similarityLine (oldModeLine <|> deletedMode <|> indexMode)
    (newModeLine <|> newFileMode <|> indexMode) <$> decodeBody bodyLines
  where
    startsWithAny prefixes line = any (isJust . (`after` line)) prefixes
    extendedHeaders =
      [ "old mode ", "new mode ", "deleted file mode ", "new file mode ", "similarity index ", "rename from "
      , "rename to ", "index "
      ]
    fileMode text = lookup (Char8.unpack text)
      [("100644", RegularMode), ("100755", ExecutableMode), ("120000", SymbolicLinkMode), ("160000", GitlinkMode)]
    similarityPercent text = case Char8.readNatural text of
      Just (percent, rest) | rest == Char8.pack "%" && percent <= 100 -> Just (SimilarityPercent percent)
      _ -> Nothing
    indexLine text = case Char8.words text of
      [_] -> Just Nothing
      [_, mode] -> Just <$> fileMode mode
      _ -> Nothing

prefixedPath :: String -> ByteString -> Maybe Path
prefixedPath prefix = unquote >=> after prefix >=> either (const Nothing) (Just . Path) . Encoding.decodeUtf8'

gitPaths :: ByteString -> Maybe (Path, Path) -> Either PatchRefusal (Path, Path)
gitPaths line renamed = malformed (find (\paths -> maybe (uncurry (==) paths) (== paths) renamed) candidates)
  where
    candidates =
      [ (oldGit, newGit)
      | ByteString.length line <= 8192
      , index <- ByteString.elemIndices 32 line
      , Just oldGit <- [prefixedPath "a/" (ByteString.take index line)]
      , Just newGit <- [prefixedPath "b/" (ByteString.drop (index + 1) line)]
      ]

unquote :: ByteString -> Maybe ByteString
unquote token = case Char8.uncons token of
  Just ('"', rest) -> Char8.pack <$> unescape (Char8.unpack rest)
  _ -> Just token
  where
    unescape "\"" = Just ""
    unescape ('\\' : high : middle : low : rest)
      | high <= '3' && all isOctDigit [high, middle, low] =
          (chr (digitToInt high * 64 + digitToInt middle * 8 + digitToInt low) :) <$> unescape rest
    unescape ('\\' : code : rest) = (:) <$> lookup code (zip "abtnvfr\"\\" "\a\b\t\n\v\f\r\"\\") <*> unescape rest
    unescape (character : rest) | character `notElem` "\\\"" = (character :) <$> unescape rest
    unescape _ = Nothing

decodeBody :: [ByteString] -> Either PatchRefusal PatchBody
decodeBody [] = Right HeadersOnly
decodeBody [line]
  | isJust (after "Binary files " line) && Char8.pack " differ" `ByteString.isSuffixOf` line = Right Binary
decodeBody (line : _) | line == Char8.pack "GIT binary patch" = Right Binary
decodeBody (oldLine : newLine : hunkLines) = do
  oldSide <- malformed (after "--- " oldLine >>= textPath "a/")
  newSide <- malformed (after "+++ " newLine >>= textPath "b/")
  decoded <- hunks hunkLines
  case decoded of
    firstHunk : remainingHunks -> Right (Unified (TextHeaders oldSide newSide) firstHunk remainingHunks)
    [] -> Left MalformedPatch
  where
    textPath prefix token
      | token == Char8.pack "/dev/null" = Just Nothing
      | otherwise = Just <$> prefixedPath prefix (fromMaybe token (ByteString.stripSuffix (Char8.pack "\t") token))
decodeBody _ = Left MalformedPatch

hunks :: [ByteString] -> Either PatchRefusal [Hunk]
hunks [] = Right []
hunks (hunkHeader : rest) = do
  (oldSide, afterOld) <- malformed (after "@@ -" hunkHeader >>= hunkRange " +")
  (newSide, _) <- malformed (hunkRange " @@" afterOld)
  let (bodyLines, next) = break (isJust . after "@@") rest
  diffLines <- traverse diffLine (filter (isNothing . after "\\") bodyLines)
  (Hunk oldSide newSide diffLines :) <$> hunks next
  where
    hunkRange separator text = do
      (start, afterStart) <- Char8.readNatural text
      let (size, remaining) = fromMaybe (1, afterStart) (after "," afterStart >>= Char8.readNatural)
      (HunkRange (LineNumber start) (LineCount size),) <$> after separator remaining
    diffLine line = case Char8.uncons line of
      Just (' ', text) -> Right (Context (SourceLine text))
      Just ('+', text) -> Right (Added (SourceLine text))
      Just ('-', text) -> Right (Removed (SourceLine text))
      Nothing -> Right (Context (SourceLine ByteString.empty))
      _ -> Left MalformedPatch

validPath :: Path -> Bool
validPath (Path text) =
  all (`notElem` map Text.pack ["", ".", ".."]) (Text.splitOn (Text.singleton '/') text) && not (Text.elem '\NUL' text)

changePaths :: Change -> (Maybe Path, Maybe Path)
changePaths (Add target) = (Nothing, Just target)
changePaths (Delete source) = (Just source, Nothing)
changePaths (Rename source target) = (Just source, Just target)
changePaths (Modify path) = (Just path, Just path)

changeOldPath :: Change -> Maybe Path
changeOldPath = fst . changePaths

changeNewPath :: Change -> Maybe Path
changeNewPath = snd . changePaths

patchFileHunks :: PatchFile -> [Hunk]
patchFileHunks file = case file.body of
  Unified _ firstHunk remainingHunks -> firstHunk : remainingHunks
  _ -> []

sides :: DiffLine -> (Maybe SourceLine, Maybe SourceLine)
sides (Context text) = (Just text, Just text)
sides (Removed text) = (Just text, Nothing)
sides (Added text) = (Nothing, Just text)

hunkOldLines :: Hunk -> [SourceLine]
hunkOldLines hunk = mapMaybe (fst . sides) hunk.body

hunkNewLines :: Hunk -> [SourceLine]
hunkNewLines hunk = mapMaybe (snd . sides) hunk.body

hunkChangedLines :: Hunk -> LineCount
hunkChangedLines hunk = LineCount (genericLength [line | line <- hunk.body, uncurry (/=) (sides line)])

patchFileChangedLines :: PatchFile -> LineCount
patchFileChangedLines file = LineCount (sum [size | LineCount size <- map hunkChangedLines (patchFileHunks file)])

hunkRangeOffset :: HunkRange -> LineCount
hunkRangeOffset (HunkRange (LineNumber start) (LineCount size)) =
  LineCount (if size == 0 || start == 0 then start else start - 1)

bounds :: HunkRange -> (Integer, Integer)
bounds range =
  let (LineCount offset, LineCount size) = (hunkRangeOffset range, range.count)
   in (toInteger offset, toInteger size)

linkChange :: PatchFile -> Bool
linkChange file = any (`elem` [Just SymbolicLinkMode, Just GitlinkMode]) [file.oldMode, file.newMode]

validHeaders :: PatchFile -> Either PatchRefusal ()
validHeaders file
  | and [paths, git, distinctRename, isNothing file.similarity || isRename, unified, modes, absentRanges, meaningful] =
      Right ()
  | otherwise = Left InvalidHeaders
  where
    (oldSide, newSide) = changePaths file.change
    paths = validPath file.gitOldPath && validPath file.gitNewPath
    git = (oldSide <|> newSide) == Just file.gitOldPath && (newSide <|> oldSide) == Just file.gitNewPath
    (isRename, distinctRename) = case file.change of
      Rename source target -> (True, source /= target)
      _ -> (False, True)
    unified = and [headers.oldPath == oldSide && headers.newPath == newSide | Unified headers _ _ <- [file.body]]
    identicalRename = isRename && file.body == HeadersOnly && file.similarity == Just (SimilarityPercent 100)
    omittedModes = identicalRename && isNothing file.oldMode && isNothing file.newMode
    modes = omittedModes || (isJust file.oldMode == isJust oldSide && isJust file.newMode == isJust newSide)
    absentRanges = and [absent oldSide hunk.oldRange && absent newSide hunk.newRange | hunk <- patchFileHunks file]
    absent side range = isJust side || range == HunkRange (LineNumber 0) (LineCount 0)
    meaningful = file.change /= Modify file.gitNewPath || file.body /= HeadersOnly || file.oldMode /= file.newMode

validHunk :: Hunk -> Either PatchRefusal ()
validHunk hunk
  | all validStart [hunk.oldRange, hunk.newRange] && counts && hunkChangedLines hunk > LineCount 0 = Right ()
  | otherwise = Left InvalidHunk
  where
    validStart (HunkRange (LineNumber start) (LineCount size)) = size == 0 || start > 0
    counts = snd (bounds hunk.oldRange) == genericLength (hunkOldLines hunk)
      && snd (bounds hunk.newRange) == genericLength (hunkNewLines hunk)

validPositions :: [Hunk] -> Either PatchRefusal ()
validPositions hunkList
  | and (zipWith follows hunkList (zip (ends (.oldRange)) (ends (.newRange)))) = Right ()
  | otherwise = Left InvalidPositions
  where
    ends side = 0 : map (uncurry (+) . bounds . side) hunkList
    follows hunk (oldEnd, newEnd) =
      let oldGap = fst (bounds hunk.oldRange) - oldEnd in oldGap >= 0 && oldGap == fst (bounds hunk.newRange) - newEnd

validTextChange :: PatchFile -> [SourceLine] -> Either PatchRefusal ()
validTextChange file sourceAfter
  | all matchesSource fileHunks && added && deleted = Right ()
  | otherwise = Left InvalidTextChange
  where
    fileHunks = patchFileHunks file
    matchesSource hunk = case bounds hunk.newRange of
      (start, size) -> start + size <= genericLength sourceAfter
        && take (fromInteger size) (drop (fromInteger start) sourceAfter) == hunkNewLines hunk
    added = isJust (changeOldPath file.change)
      || (all (null . hunkOldLines) fileHunks && concatMap hunkNewLines fileHunks == sourceAfter)
    deleted = isJust (changeNewPath file.change) || null sourceAfter

removedLine :: PatchFile -> LineNumber -> Bool
removedLine file (LineNumber number) = any removes (patchFileHunks file)
  where
    removes hunk =
      toInteger number `elem` [fst (bounds hunk.oldRange) + index | (index, (_, Nothing)) <- zip [1 ..] (oldSide hunk)]
    oldSide hunk = filter (isJust . fst) (map sides hunk.body)
