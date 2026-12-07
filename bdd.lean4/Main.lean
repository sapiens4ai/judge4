/-
<?why> one command runs every acceptance test
<?what> all flows each followed by all invariants and the spec rules nothing covers
<?how> lake exe bdd with an optional judge binary path
-/
import Flows
import Invariants
import ApiTable

def specPropRules : IO (List String) := do
  let mut rules := []
  for entry in ← System.FilePath.readDir "spec.lean4" do
    let lines := (← IO.FS.readFile entry.path).splitOn "\n"
    let space := ((lines.find? (·.startsWith "namespace ")).getD "").splitOn " " |>.getLastD ""
    for (line, index) in lines.zipIdx do
      let declaration := (lines.drop index).takeWhile (· != "")
      let signature := (((" ".intercalate declaration).splitOn ":=").headD "").trimAsciiEnd.toString
      if line.startsWith "def " && signature.endsWith ": Prop" then
        rules := s!"{space}.{(line.splitOn " ").getD 1 ""}" :: rules
  pure rules.mergeSort

def main (args : List String) : IO UInt32 := do
  let judgeArg : System.FilePath := args.headD "judge"
  let projectDir ← IO.currentDir
  let judge := if judgeArg.isAbsolute then judgeArg else projectDir / judgeArg
  let mockCache ← IO.mkRef none
  let mut failed := 0
  let mut runs := []
  IO.println s!"table rows: {generatedRows.length} generated, {extraRows.length} hand written"
  for flow in flows ++ tableRows do
    let (failures, observed) ← runFlow judge mockCache flow invariants
    failed := failed + failures
    runs := runs ++ observed.toList
  failed := failed + (← runCrossRunCheck judge sameCodeSameMessage runs)
  let covered := (flows.flatMap (·.covers) ++ expected.covers ++ invariants.flatMap (·.covers) ++ sameCodeSameMessage.covers).map toString
  let uncovered := (← specPropRules).filter (!covered.contains ·)
  IO.println s!"uncovered spec rules ({uncovered.length}): {", ".intercalate uncovered}"
  IO.println s!"{failed} failed"
  pure (if failed == 0 then 0 else 1)
