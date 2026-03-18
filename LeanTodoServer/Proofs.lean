import LeanTodoServer.Todo
import LeanTodoServer.Json

namespace LeanTodoServer

/-- A well-formed store has all todo ids strictly less than `nextId`. -/
def TodoStore.WellFormed (s : TodoStore) : Prop :=
  ∀ t ∈ s.todos, t.id < s.nextId

/-! ## Tier 1: TodoStore.empty -/

theorem get_empty (id : Nat) : TodoStore.empty.get id = none := by
  simp [TodoStore.get, TodoStore.empty]

theorem empty_wf : TodoStore.empty.WellFormed := by
  simp [TodoStore.WellFormed, TodoStore.empty]

/-! ## Tier 2: TodoStore.create field correctness -/

theorem create_id (s : TodoStore) (title : String) :
    (s.create title).2.id = s.nextId := rfl

theorem create_title (s : TodoStore) (title : String) :
    (s.create title).2.title = title := rfl

theorem create_not_completed (s : TodoStore) (title : String) :
    (s.create title).2.completed = false := rfl

theorem create_nextId (s : TodoStore) (title : String) :
    (s.create title).1.nextId = s.nextId + 1 := rfl

theorem create_size (s : TodoStore) (title : String) :
    (s.create title).1.todos.size = s.todos.size + 1 := by
  simp [TodoStore.create]

/-! ## Tier 3: WellFormed preservation + create-then-get -/

theorem create_wf {s : TodoStore} {title : String} (hw : s.WellFormed) :
    (s.create title).1.WellFormed := by
  intro t ht
  simp only [TodoStore.create, Array.mem_push] at ht
  show t.id < s.nextId + 1
  rcases ht with h | rfl
  · exact Nat.lt_succ_of_lt (hw t h)
  · simp

theorem create_then_get {s : TodoStore} {title : String} (hw : s.WellFormed) :
    (s.create title).1.get s.nextId = some (s.create title).2 := by
  simp only [TodoStore.get, TodoStore.create]
  have h1 : s.todos.find? (fun t => t.id == s.nextId) = none := by
    rw [Array.find?_eq_none]
    intro t ht
    have := hw t ht
    simp
    omega
  rw [Array.find?_push, h1]
  simp

/-! ## Tier 4: TodoStore.delete correctness -/

theorem delete_removes {s : TodoStore} {id : Nat} (h : (s.delete id).2 = true) :
    (s.delete id).1.get id = none := by
  have hlt : (s.todos.filter fun t => t.id != id).size < s.todos.size := by
    simp only [TodoStore.delete] at h
    split at h
    · assumption
    · contradiction
  simp only [TodoStore.delete, TodoStore.get, if_pos hlt]
  simp [Array.find?_filter, Array.find?_eq_none]

theorem delete_idempotent {s : TodoStore} {id : Nat} (h : s.get id = none) :
    (s.delete id).2 = false := by
  simp only [TodoStore.delete, TodoStore.get] at *
  rw [Array.find?_eq_none] at h
  have hfilt : (s.todos.filter fun t => t.id != id) = s.todos := by
    rw [Array.filter_eq_self]
    intro t ht
    have := h t ht
    simp_all [bne_iff_ne, beq_iff_eq]
  rw [hfilt]
  simp

/-! ## Tier 5: JSON extractors -/

theorem getStr?_str (s : String) : JsonValue.getStr? (.str s) = some s := rfl

theorem getBool?_bool (b : Bool) : JsonValue.getBool? (.bool b) = some b := rfl

end LeanTodoServer
