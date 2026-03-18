import LeanTodoServer.Json

namespace LeanTodoServer

structure Todo where
  id : Nat
  title : String
  completed : Bool
  deriving Inhabited

def Todo.toJson (t : Todo) : JsonValue :=
  .obj #[("id", .num ↑t.id), ("title", .str t.title), ("completed", .bool t.completed)]

structure TodoStore where
  todos : Array Todo
  nextId : Nat
  deriving Inhabited

namespace TodoStore

def empty : TodoStore := { todos := #[], nextId := 1 }

def get (s : TodoStore) (id : Nat) : Option Todo :=
  s.todos.find? fun t => t.id == id

def create (s : TodoStore) (title : String) : TodoStore × Todo :=
  let todo : Todo := { id := s.nextId, title, completed := false }
  ({ todos := s.todos.push todo, nextId := s.nextId + 1 }, todo)

def update (s : TodoStore) (id : Nat) (title : Option String) (completed : Option Bool)
    : TodoStore × Option Todo :=
  let (newTodos, found) := s.todos.foldl (fun (arr, found) t =>
    if t.id == id then
      let t' := { t with title := title.getD t.title, completed := completed.getD t.completed }
      (arr.push t', some t')
    else (arr.push t, found)) (#[], none)
  ({ s with todos := newTodos }, found)

def delete (s : TodoStore) (id : Nat) : TodoStore × Bool :=
  let filtered := s.todos.filter fun t => t.id != id
  if filtered.size < s.todos.size then
    ({ s with todos := filtered }, true)
  else
    (s, false)

end TodoStore
end LeanTodoServer
