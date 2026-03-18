namespace LeanTodoServer

/-- A JSON value. -/
inductive JsonValue where
  | null
  | bool (b : Bool)
  | num (n : Int)
  | str (s : String)
  | arr (elems : Array JsonValue)
  | obj (fields : Array (String × JsonValue))
  deriving Inhabited

namespace JsonValue

private def escapeString (s : String) : String :=
  s.foldl (fun acc c =>
    if c == '"' then (acc.push '\\').push '"'
    else if c == '\\' then (acc.push '\\').push '\\'
    else if c == '\n' then (acc.push '\\').push 'n'
    else if c == '\r' then (acc.push '\\').push 'r'
    else if c == '\t' then (acc.push '\\').push 't'
    else acc.push c) ""

/-- Serialize a JsonValue to a JSON string. -/
partial def toJsonString : JsonValue → String
  | .null => "null"
  | .bool true => "true"
  | .bool false => "false"
  | .num n => toString n
  | .str s => "\"" ++ escapeString s ++ "\""
  | .arr elems =>
    let s := elems.foldl (fun acc v =>
      (if acc.isEmpty then "[" else acc ++ ", ") ++ toJsonString v) ""
    if s.isEmpty then "[]" else s ++ "]"
  | .obj fields =>
    let s := fields.foldl (fun acc (k, v) =>
      (if acc.isEmpty then "{" else acc ++ ", ") ++
      "\"" ++ escapeString k ++ "\": " ++ toJsonString v) ""
    if s.isEmpty then "{}" else s ++ "}"

instance : ToString JsonValue := ⟨toJsonString⟩

/-- Look up a field in a JSON object. -/
def getField? (j : JsonValue) (key : String) : Option JsonValue :=
  match j with
  | .obj fields => (fields.find? fun (k, _) => k == key).map Prod.snd
  | _ => none

/-- Extract a string value. -/
def getStr? : JsonValue → Option String
  | .str s => some s
  | _ => none

/-- Extract a boolean value. -/
def getBool? : JsonValue → Option Bool
  | .bool b => some b
  | _ => none

-- Simple recursive-descent JSON parser

private structure PState where
  input : String
  pos : String.Pos.Raw
  deriving Inhabited

private def mkPState (s : String) : PState := { input := s, pos := ⟨0⟩ }

private def peek (p : PState) : Option Char :=
  if String.Pos.Raw.atEnd p.input p.pos then none
  else some (String.Pos.Raw.get p.input p.pos)

private def adv (p : PState) : PState :=
  if String.Pos.Raw.atEnd p.input p.pos then p
  else { p with pos := String.Pos.Raw.next p.input p.pos }

private partial def skipWs (p : PState) : PState :=
  match peek p with
  | some ' ' | some '\n' | some '\r' | some '\t' => skipWs (adv p)
  | _ => p

private def expect (p : PState) (c : Char) : Option PState :=
  if peek p == some c then some (adv p) else none

private partial def pString (p : PState) : Option (String × PState) := do
  let p ← expect p '"'
  let rec go (p : PState) (acc : String) : Option (String × PState) :=
    match peek p with
    | none => none
    | some '"' => some (acc, adv p)
    | some '\\' =>
      let p2 := adv p
      match peek p2 with
      | some '"' => go (adv p2) (acc ++ "\"")
      | some '\\' => go (adv p2) (acc ++ "\\")
      | some '/' => go (adv p2) (acc ++ "/")
      | some 'n' => go (adv p2) (acc ++ "\n")
      | some 'r' => go (adv p2) (acc ++ "\r")
      | some 't' => go (adv p2) (acc ++ "\t")
      | _ => none
    | some c => go (adv p) (acc.push c)
  go p ""

private partial def pNumber (p : PState) : Option (Int × PState) := do
  let neg := peek p == some '-'
  let p := if neg then adv p else p
  let rec go (p : PState) (n : Nat) (ok : Bool) : Option (Int × PState) :=
    match peek p with
    | some c =>
      if '0' ≤ c && c ≤ '9' then
        go (adv p) (n * 10 + (c.val.toNat - '0'.val.toNat)) true
      else if ok then some (if neg then -↑n else ↑n, p)
      else none
    | none => if ok then some (if neg then -↑n else ↑n, p) else none
  go p 0 false

private partial def pKeyword (p : PState) (kw : String) (v : JsonValue)
    : Option (JsonValue × PState) := do
  let rec go (p : PState) (i : String.Pos.Raw) : Option PState :=
    if String.Pos.Raw.atEnd kw i then some p
    else if peek p == some (String.Pos.Raw.get kw i) then
      go (adv p) (String.Pos.Raw.next kw i)
    else none
  let p ← go p ⟨0⟩
  some (v, p)

private partial def pValue (p : PState) : Option (JsonValue × PState) := do
  let p := skipWs p
  match peek p with
  | some '"' =>
    let (s, p) ← pString p
    return (.str s, p)
  | some '{' => pObj p
  | some '[' => pArr p
  | some 't' => pKeyword p "true" (.bool true)
  | some 'f' => pKeyword p "false" (.bool false)
  | some 'n' => pKeyword p "null" .null
  | some c =>
    if c == '-' || ('0' ≤ c && c ≤ '9') then
      let (n, p) ← pNumber p
      return (.num n, p)
    else none
  | none => none
where
  pObj (p : PState) : Option (JsonValue × PState) := do
    let p ← expect p '{'
    let p := skipWs p
    if peek p == some '}' then return (.obj #[], adv p)
    let rec go (p : PState) (fs : Array (String × JsonValue))
        : Option (JsonValue × PState) := do
      let p := skipWs p
      let (k, p) ← pString p
      let p := skipWs p
      let p ← expect p ':'
      let (v, p) ← pValue p
      let fs := fs.push (k, v)
      let p := skipWs p
      match peek p with
      | some ',' => go (adv p) fs
      | some '}' => some (.obj fs, adv p)
      | _ => none
    go p #[]
  pArr (p : PState) : Option (JsonValue × PState) := do
    let p ← expect p '['
    let p := skipWs p
    if peek p == some ']' then return (.arr #[], adv p)
    let rec go (p : PState) (es : Array JsonValue)
        : Option (JsonValue × PState) := do
      let (v, p) ← pValue p
      let es := es.push v
      let p := skipWs p
      match peek p with
      | some ',' => go (adv p) es
      | some ']' => some (.arr es, adv p)
      | _ => none
    go p #[]

/-- Parse a JSON string into a JsonValue. -/
def parse (s : String) : Option JsonValue :=
  (pValue (mkPState s)).map Prod.fst

end JsonValue
end LeanTodoServer
