import Lake
open Lake DSL

package judge

@[default_target]
lean_lib JudgeSpec where
  srcDir := "spec.lean4"
  roots := #[`«Api.hs.spec», `«Keys.hs.spec», `«Storage.hs.spec»,
    `«Eval.hs.spec», `«Worker.hs.spec», `«Runtime.hs.spec», `«Report.hs.spec»,
    `«Input.hs.spec», `«Patch.hs.spec»]

lean_lib Bdd where
  srcDir := "bdd.lean4"
  roots := #[`Harness, `Flows, `Invariants, `ApiTable]

@[default_target]
lean_exe bdd where
  srcDir := "bdd.lean4"
  root := `Main
