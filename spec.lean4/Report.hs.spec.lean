/-
<?why> give developers actionable evidence for introduced bugs
<?what> reviewer findings and saved reports
<?how> partition candidates by source references and derive the outcome
-/
import «Input.hs.spec»

namespace Report

open Patch Input

abbrev Title := String

abbrev Explanation := String

structure Lines where
  startLine : LineNumber
  endLine : LineNumber
  deriving DecidableEq

structure Reference where
  file : Path
  lines : Lines
  deriving DecidableEq

structure Evidence where
  references : List Reference
  causalPath : Explanation
  missingSafeguard : Option Explanation
  deriving DecidableEq

structure Finding extends Reference where
  title : Title
  description : Explanation
  evidence : Evidence
  deriving DecidableEq

inductive DropReason where
  | invalidFile | invalidRange

structure DroppedFinding where
  finding : Finding
  reference : Reference
  reason : DropReason

inductive Outcome where
  | approve | request_changes | nothing_to_review

structure Report where
  findings : List Finding
  dropped_findings : List DroppedFinding
  outcome : Outcome

/-<proposition>references may name any source text or the old path of a deleted file-/
def ReferenceFile (index : SourceIndex) (path : Path) : Prop :=
  let surviving : Prop := ∃ file ∈ index.textFiles, file.path = path
  let deleted : Prop := ∃ file ∈ index.changedFiles, ¬ LinkChange file ∧ file.change = .delete path
  surviving ∨ deleted

/-<proposition>deleted ranges are wholly removed and surviving ranges fit the source text-/
def ValidReference (index : SourceIndex) (reference : Reference) : Prop :=
  let startLine : LineNumber := reference.lines.startLine
  let endLine : LineNumber := reference.lines.endLine
  let ordered : Prop := 0 < startLine ∧ startLine ≤ endLine
  let surviving : Prop := ∃ file ∈ index.textFiles, file.path = reference.file ∧ endLine ≤ file.lines.length
  let deleted : Prop := ∃ file ∈ index.changedFiles, ¬ LinkChange file ∧ file.change = .delete reference.file ∧
    ∀ number, startLine ≤ number → number ≤ endLine → RemovedLine file number
  let correctImage : Prop := surviving ∨ deleted
  ordered ∧ correctImage

/-<proposition>the server checks primary and evidence locations by the same rule-/
def ValidFinding (index : SourceIndex) (finding : Finding) : Prop :=
  ∀ reference ∈ finding.toReference :: finding.evidence.references, ValidReference index reference

/-<proposition>a drop identifies an actual invalid reference and states its reason-/
def ValidDrop (index : SourceIndex) (drop : DroppedFinding) : Prop :=
  let cited : Prop := drop.reference ∈ drop.finding.toReference :: drop.finding.evidence.references
  let known : Prop := ReferenceFile index drop.reference.file
  let reason : Prop := match drop.reason with
    | .invalidFile => ¬ known
    | .invalidRange => known ∧ ¬ ValidReference index drop.reference
  cited ∧ reason

/-<proposition>partition all model candidates solely by reference validity before saving-/
def ServerPartition (index : SourceIndex) (candidates : List Finding) (report : Report) : Prop :=
  let accounted : Prop := candidates.Perm (report.findings ++ report.dropped_findings.map DroppedFinding.finding)
  let kept : Prop := ∀ finding ∈ report.findings, ValidFinding index finding
  let rejected : Prop := ∀ drop ∈ report.dropped_findings, ValidDrop index drop
  accounted ∧ kept ∧ rejected

/-<proposition>review changed regular text and text renames while listing other changes-/
def ReviewsFile (index : SourceIndex) (file : PatchFile) : Prop :=
  let modeOnly : Prop := file.change = .modify file.gitNewPath ∧ file.body = .headersOnly
  let textImage : Prop := match file.change.newPath with
    | none => file.body ≠ .binary
    | some path => ∃ text ∈ index.textFiles, text.path = path
  let ordinaryText : Prop := ¬ LinkChange file ∧ file.body ≠ .binary ∧ textImage
  ordinaryText ∧ ¬ modeOnly

/-<proposition>only changes to text lines and renames of text files need a review-/
def NothingToReview (index : SourceIndex) : Prop :=
  let untouched : PatchFile → Prop := fun file =>
    file.changedLines = 0 ∧ ¬ (file.change matches .rename _ _)
  ∀ file ∈ index.changedFiles, ReviewsFile index file → untouched file

/-<proposition>completed reports use the patch and the kept findings to determine the verdict-/
def CompletedOutcome (index : SourceIndex) (report : Report) : Prop :=
  let noWork : Prop := NothingToReview index
  let emptyReport : Prop := report.findings = []
  let skipped : Prop := noWork ∧ emptyReport
  let approved : Prop := ¬ noWork ∧ emptyReport
  let changesRequested : Prop := ¬ noWork ∧ ¬ emptyReport
  match report.outcome with
  | .nothing_to_review => skipped
  | .approve => approved
  | .request_changes => changesRequested

end Report
