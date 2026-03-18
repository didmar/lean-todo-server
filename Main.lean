import LeanTodoServer.Server

open LeanTodoServer

def main : IO Unit := do
  let store ← IO.mkRef TodoStore.empty
  startServer 8080 store
