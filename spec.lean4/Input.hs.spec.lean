/-
<?why> reject unsafe or inconsistent submissions before review
<?what> multipart source and git patch admission
<?how> derive the source index from decoded entries and hunks
-/
import «Patch.hs.spec»

namespace Input

open Patch

abbrev Bytes := Nat

abbrev FileCount := Nat

abbrev FileBytes := List UInt8

structure Config where
  requestBytes : {n : Bytes // 0 < n}
  compressedBytes : {n : Bytes // 0 < n}
  unpackedBytes : {n : Bytes // 0 < n}
  archiveFiles : {n : FileCount // 0 < n}
  perFileBytes : {n : Bytes // 0 < n}
  patchBytes : {n : Bytes // 0 < n}
  changedLines : {n : LineCount // 0 < n}
  changedFiles : {n : FileCount // 0 < n}

structure RegularFile where
  bytes : FileBytes
  deriving DecidableEq

inductive EntryKind where
  | regularFile (contents : RegularFile)
  | directory | symbolicLink | hardLink | otherSpecial
  deriving DecidableEq

structure Entry where
  path : Path
  kind : EntryKind
  deriving DecidableEq

structure TextFile where
  path : Path
  lines : List SourceLine
  deriving DecidableEq

structure SourceIndex where
  entries : List Entry
  textFiles : List TextFile
  changedFiles : List PatchFile

inductive MultipartPart where
  | sourceTarGz (entries : List Entry)
  | gitPatch (files : List PatchFile)
  | malformed

structure Submission where
  source : MultipartPart
  patch : MultipartPart
  requestBytes : Bytes
  compressedBytes : Bytes
  patchBytes : Bytes

/-<proposition>default git text detection checks for nul bytes in the leading bytes-/
def GitTextFile (file : RegularFile) : Prop :=
  0 ∉ file.bytes.take 8000

/-<proposition>lines reconstruct the original bytes with an optional final newline-/
def FileLines (file : RegularFile) (lines : List SourceLine) : Prop :=
  let joined : FileBytes := [10].intercalate lines
  let noEmbeddedNewline : Prop := ∀ line ∈ lines, 10 ∉ line
  let emptyFile : Prop := lines = [] ∧ file.bytes = []
  let terminated : Prop := lines ≠ [] ∧ file.bytes = joined ++ [10]
  let unterminated : Prop := lines.getLast?.any (fun line => !line.isEmpty) ∧ file.bytes = joined
  let reconstructed : Prop := emptyFile ∨ terminated ∨ unterminated
  noEmbeddedNewline ∧ reconstructed

/-<proposition>tar paths may start with ./ and directories may have one trailing slash-/
def Entry.archivePath (entry : Entry) : Path :=
  let path : Path := (entry.path.dropPrefix "./").toString
  if entry.kind = .directory then (path.dropSuffix "/").toString else path

/-<proposition>the ./ directory that tar -C dir . writes is the upload root, not an entry-/
def Entry.isRoot (entry : Entry) : Bool :=
  decide (entry.kind = .directory ∧ entry.archivePath ∈ ["", "."])

/-<proposition>the upload root and any .git folder are skipped: not unpacked, not read, not counted-/
def Entry.skipped (entry : Entry) : Bool :=
  entry.isRoot || decide (".git" ∈ entry.archivePath.splitOn "/")

/-<proposition>the entries that count, under their canonical paths-/
def keptEntries (entries : List Entry) : List Entry :=
  (entries.filter (fun entry => !entry.skipped)).map fun entry => {entry with path := entry.archivePath}

/-<proposition>archive entries have unique safe paths with only directories as ancestors-/
def ArchiveSafe (entries : List Entry) : Prop :=
  let listed : List Entry := entries.filter (fun entry => !entry.skipped)
  let safe : Prop := ∀ entry ∈ listed, ValidPath entry.archivePath ∧ entry.kind ≠ .otherSpecial
  let directories : Prop := ∀ parent ∈ listed, ∀ child ∈ listed,
    child.archivePath.startsWith (parent.archivePath ++ "/") → parent.kind = .directory
  let uniquePaths : Prop := (listed.map Entry.archivePath).Nodup
  safe ∧ directories ∧ uniquePaths

/-<proposition>unpack regular files and directories and let tools read only regular text-/
def ArchiveAccess (entry : Entry) (extracted toolReadable : Bool) : Prop :=
  match entry.kind with
  | .regularFile file => extracted = true ∧ (toolReadable = true ↔ GitTextFile file)
  | .directory => extracted = true ∧ toolReadable = false
  | _ => extracted = false ∧ toolReadable = false

/-<proposition>the review index contains the canonical entries text lines and changes of this upload-/
def UploadIndex (upload : Submission) (index : SourceIndex) : Prop :=
  let indexedText : TextFile → Prop := fun text => ∃ entry ∈ index.entries, ∃ contents,
    entry.path = text.path ∧ entry.kind = .regularFile contents ∧ GitTextFile contents ∧ FileLines contents text.lines
  let textCoverage : Prop := ∀ text, text ∈ index.textFiles ↔ indexedText text
  let uniqueTexts : Prop := (index.textFiles.map TextFile.path).Nodup
  let source : Prop := ∃ entries, upload.source = .sourceTarGz entries ∧
    index.entries = keptEntries entries
  let patch : Prop := upload.patch = .gitPatch index.changedFiles
  source ∧ patch ∧ uniqueTexts ∧ textCoverage

/-<proposition>ordinary changes match the surviving source and deleted files have no after image-/
def PatchImage (entries : List Entry) (file : PatchFile) : Prop :=
  let regularAt : Path → RegularFile → Prop := fun path contents =>
    ∃ entry ∈ entries, entry.path = path ∧ entry.kind = .regularFile contents
  let compatible : RegularFile → Prop := fun contents =>
    let binary : Prop := ¬ GitTextFile contents → file.hunks = []
    let sourceText : Prop := ∃ lines, FileLines contents lines ∧ ValidTextChange file lines
    let text : Prop := GitTextFile contents → match file.body with
      | .binary => file.change.oldPath.isSome
      | _ => sourceText
    binary ∧ text
  let surviving : Prop := ∀ path, file.change.newPath = some path → ∃ contents, regularAt path contents ∧ compatible contents
  let deleted : Prop := ∀ path, file.change = .delete path → (¬ ∃ contents, regularAt path contents) ∧ ValidTextChange file []
  surviving ∧ deleted

/-<proposition>a rename without mode headers can identify a skipped link or directory at its destination-/
def UncheckedImage (entries : List Entry) (file : PatchFile) : Prop :=
  let headerOnlyRename : Prop := file.change = .rename file.gitOldPath file.gitNewPath ∧ file.oldMode = none ∧ file.newMode = none
  let specialEntry : Entry → Prop := fun entry => entry.kind = .symbolicLink ∨ entry.kind = .directory
  let specialDestination : Prop := ∃ entry ∈ entries, entry.archivePath = file.gitNewPath ∧ specialEntry entry
  let specialRename : Prop := headerOnlyRename ∧ specialDestination
  LinkChange file ∨ specialRename

/-<proposition>all changes have valid headers and hunks and ordinary files also match the source-/
def ValidPatch (entries : List Entry) (files : List PatchFile) : Prop :=
  let oldPaths : List Path := files.filterMap fun file => file.change.oldPath
  let newPaths : List Path := files.filterMap fun file => file.change.newPath
  let renamed : Prop := ∀ file ∈ files, ¬ UncheckedImage entries file → ∀ src dst, file.change = .rename src dst → src ∉ newPaths →
    ¬ ∃ entry ∈ entries, entry.path = src ∧ (entry.kind matches .regularFile _)
  let structureValid : Prop := ∀ file ∈ files, ValidHeaders file ∧ ValidPositions file.hunks ∧ ∀ hunk ∈ file.hunks, ValidHunk hunk
  let images : Prop := ∀ file ∈ files, ¬ UncheckedImage entries file → PatchImage entries file
  let uniquePaths : Prop := oldPaths.Nodup ∧ newPaths.Nodup
  uniquePaths ∧ renamed ∧ structureValid ∧ images

/-<proposition>bound the envelope and every available decoded measurement independently-/
def WithinLimits (config : Config) (upload : Submission) : Prop :=
  let envelope : Prop := upload.requestBytes ≤ config.requestBytes.val ∧ upload.patchBytes ≤ config.patchBytes.val ∧
    upload.compressedBytes ≤ config.compressedBytes.val
  let archive : Prop := ∀ entries, upload.source = .sourceTarGz entries →
    let sizes : List Bytes := (keptEntries entries).filterMap fun entry => match entry.kind with
      | .regularFile file => some file.bytes.length
      | _ => none
    sizes.length ≤ config.archiveFiles.val ∧ sizes.sum ≤ config.unpackedBytes.val ∧ ∀ size ∈ sizes, size ≤ config.perFileBytes.val
  let change : Prop := ∀ files, upload.patch = .gitPatch files →
    (files.map PatchFile.changedLines).sum ≤ config.changedLines.val ∧ files.length ≤ config.changedFiles.val
  envelope ∧ archive ∧ change

/-<proposition>require both decoded multipart fields and validate the source and patch before admission-/
def Admissible (config : Config) (upload : Submission) : Prop :=
  match upload.source, upload.patch with
  | .sourceTarGz entries, .gitPatch files =>
    let validSource : Prop := ArchiveSafe entries
    let validPatch : Prop := ValidPatch (keptEntries entries) files
    let withinLimits : Prop := WithinLimits config upload
    validSource ∧ validPatch ∧ withinLimits
  | _, _ => False

end Input
