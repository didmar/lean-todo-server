import Lake
open Lake DSL

package «lean-todo-server» where
  leanOptions := #[
    ⟨`autoImplicit, false⟩
  ]

lean_lib LeanTodoServer where
  srcDir := "."

@[default_target]
lean_exe «lean-todo-server» where
  root := `Main
