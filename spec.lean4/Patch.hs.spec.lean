/-
<?why> check git changes without the old source tree
<?what> decoded git headers and unified diff hunks
<?how> compare paths counts coordinates and surviving lines
-/

namespace Patch

abbrev Path := String

abbrev PathComponent := String

abbrev SourceLine := List UInt8

abbrev LineNumber := Nat

abbrev LineCount := Nat

abbrev SimilarityPercent := Nat

inductive FileMode where
  | regular | executable | symbolicLink | gitlink
  deriving DecidableEq

inductive Change where
  | add (newPath : Path)
  | delete (oldPath : Path)
  | rename (oldPath newPath : Path)
  | modify (path : Path)
  deriving DecidableEq

inductive DiffLine where
  | context (text : SourceLine)
  | add (text : SourceLine)
  | remove (text : SourceLine)
  deriving DecidableEq

structure HunkRange where
  startLine : LineNumber
  count : LineCount

structure Hunk where
  oldRange : HunkRange
  newRange : HunkRange
  body : List DiffLine

structure TextHeaders where
  oldPath : Option Path
  newPath : Option Path

inductive PatchBody where
  | headersOnly
  | binary
  | unified (headers : TextHeaders) (firstHunk : Hunk) (remainingHunks : List Hunk)

structure PatchFile where
  gitOldPath : Path
  gitNewPath : Path
  change : Change
  similarity : Option {percent : SimilarityPercent // percent ≤ 100}
  oldMode : Option FileMode
  newMode : Option FileMode
  body : PatchBody

/-<proposition>repository paths use canonical relative components inside the upload-/
def ValidPath (path : Path) : Prop :=
  let components : List PathComponent := path.splitOn "/"
  let ordinary : Prop := ∀ component ∈ components, component ∉ ["", ".", ".."]
  let noNul : Prop := ¬ path.toList.contains '\x00'
  ordinary ∧ noNul

/-<proposition>the old path is absent for additions-/
def Change.oldPath : Change → Option Path
  | .add _ => none
  | .delete path | .modify path | .rename path _ => some path

/-<proposition>the new path is absent for deletions-/
def Change.newPath : Change → Option Path
  | .delete _ => none
  | .add path | .modify path | .rename _ path => some path

/-<proposition>only unified text patches have hunks-/
def PatchFile.hunks (file : PatchFile) : List Hunk :=
  match file.body with
  | .unified _ firstHunk remainingHunks => firstHunk :: remainingHunks
  | .binary | .headersOnly => []

/-<proposition>context and removals occupy old line numbers-/
def Hunk.oldLines (hunk : Hunk) : List SourceLine :=
  hunk.body.filterMap fun line => match line with
    | .context text | .remove text => some text
    | .add _ => none

/-<proposition>context and additions occupy new line numbers-/
def Hunk.newLines (hunk : Hunk) : List SourceLine :=
  hunk.body.filterMap fun line => match line with
    | .context text | .add text => some text
    | .remove _ => none

/-<proposition>count each added and removed line-/
def Hunk.changedLines (hunk : Hunk) : LineCount :=
  hunk.body.countP fun line => !(line matches .context _)

/-<proposition>sum text changes across all hunks-/
def PatchFile.changedLines (file : PatchFile) : LineCount :=
  (file.hunks.map Hunk.changedLines).sum

/-<proposition>empty ranges follow their start line and nonempty ranges begin on it-/
def HunkRange.offset (range : HunkRange) : LineCount :=
  if range.count = 0 then range.startLine else range.startLine - 1

/-<proposition>symlink and submodule changes carry metadata on either side of the patch-/
def LinkChange (file : PatchFile) : Prop :=
  let linkMode : Option FileMode → Prop := fun mode => mode = some .symbolicLink ∨ mode = some .gitlink
  linkMode file.oldMode ∨ linkMode file.newMode

/-<proposition>git paths agree with the change and unified headers use absent sides for dev null-/
def ValidHeaders (file : PatchFile) : Prop :=
  let oldPath : Option Path := file.change.oldPath
  let newPath : Option Path := file.change.newPath
  let paths : Prop := ValidPath file.gitOldPath ∧ ValidPath file.gitNewPath
  let git : Prop := oldPath.or newPath = some file.gitOldPath ∧ newPath.or oldPath = some file.gitNewPath
  let rename : Prop := ∀ src dst, file.change = .rename src dst → src ≠ dst
  let unified : Prop := ∀ headers firstHunk remainingHunks, file.body = .unified headers firstHunk remainingHunks →
    headers.oldPath = oldPath ∧ headers.newPath = newPath
  let isRename : Prop := file.change matches .rename _ _
  let similarity : Prop := file.similarity.isSome → isRename
  let identicalRename : Prop := isRename ∧ file.body = .headersOnly ∧ file.similarity.map Subtype.val = some 100
  let omittedModes : Prop := identicalRename ∧ file.oldMode = none ∧ file.newMode = none
  let explicitModes : Prop := file.oldMode.isSome = oldPath.isSome ∧ file.newMode.isSome = newPath.isSome
  let modes : Prop := omittedModes ∨ explicitModes
  let absentRanges : Prop := ∀ hunk ∈ file.hunks,
    (oldPath = none → hunk.oldRange = ⟨0, 0⟩) ∧ (newPath = none → hunk.newRange = ⟨0, 0⟩)
  let meaningful : Prop := file.change = .modify file.gitNewPath → file.body ≠ .headersOnly ∨ file.oldMode ≠ file.newMode
  paths ∧ git ∧ rename ∧ similarity ∧ unified ∧ modes ∧ absentRanges ∧ meaningful

/-<proposition>hunk ranges count their side of the body and start at valid coordinates-/
def ValidHunk (hunk : Hunk) : Prop :=
  let oldRange : HunkRange := hunk.oldRange
  let newRange : HunkRange := hunk.newRange
  let starts : Prop := (0 < oldRange.count → 0 < oldRange.startLine) ∧ (0 < newRange.count → 0 < newRange.startLine)
  let counts : Prop := oldRange.count = hunk.oldLines.length ∧ newRange.count = hunk.newLines.length
  let changed : Prop := 0 < hunk.changedLines
  starts ∧ counts ∧ changed

/-<proposition>ordered hunks leave equal untouched gaps in both images including before the first hunk-/
def ValidPositions (hunks : List Hunk) : Prop :=
  let oldEnds : List LineCount := 0 :: hunks.map fun hunk => hunk.oldRange.offset + hunk.oldRange.count
  let newEnds : List LineCount := 0 :: hunks.map fun hunk => hunk.newRange.offset + hunk.newRange.count
  let follows : Hunk → LineCount × LineCount → Prop := fun hunk ends =>
    ∃ gap : LineCount, hunk.oldRange.offset = ends.1 + gap ∧ hunk.newRange.offset = ends.2 + gap
  ∀ pair ∈ hunks.zip (oldEnds.zip newEnds), follows pair.1 pair.2

/-<proposition>text additions span the whole new file and deletions have no surviving lines-/
def ValidTextChange (file : PatchFile) (sourceAfter : List SourceLine) : Prop :=
  let matchesSource : Hunk → Prop := fun hunk =>
    let range : HunkRange := hunk.newRange
    range.offset + range.count ≤ sourceAfter.length ∧ ((sourceAfter.drop range.offset).take range.count) = hunk.newLines
  let hunks : Prop := ∀ hunk ∈ file.hunks, matchesSource hunk
  let added : Prop := file.change.oldPath = none →
    (file.hunks.flatMap Hunk.oldLines).isEmpty ∧ file.hunks.flatMap Hunk.newLines = sourceAfter
  let deleted : Prop := file.change.newPath = none → sourceAfter = []
  hunks ∧ added ∧ deleted

/-<proposition>a removed line is numbered on the old side ignoring added lines-/
def RemovedLine (file : PatchFile) (lineNumber : LineNumber) : Prop :=
  let removesAt : Hunk → LineCount → Prop := fun hunk index =>
    ∃ text, hunk.body[index]? = some (.remove text)
  let oldPrefixSize : Hunk → LineCount → LineCount := fun hunk index =>
    (hunk.body.take index).countP fun line => !(line matches .add _)
  let numberedRemoval : Hunk → LineCount → Prop := fun hunk index =>
    removesAt hunk index ∧ lineNumber = hunk.oldRange.offset + oldPrefixSize hunk index + 1
  let inPatch : Prop := ∃ hunk ∈ file.hunks, ∃ index, numberedRemoval hunk index
  inPatch

end Patch
