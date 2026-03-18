import Std.Internal.Async.TCP
import LeanTodoServer.Http
import LeanTodoServer.Todo
import LeanTodoServer.Json

open Std.Internal.IO.Async.TCP.Socket (Server Client)
open Std.Net (SocketAddress IPv4Addr)

namespace LeanTodoServer

private def parseContentLength (headerSection : String) : Nat :=
  let lines := headerSection.splitOn "\r\n"
  lines.foldl (fun acc line =>
    if line.toLower.startsWith "content-length:" then
      match (line.drop 15).trim.toNat? with
      | some n => n
      | none => acc
    else acc) 0

private partial def recvRequest (client : Client) : IO String := do
  let mut buf := ByteArray.empty
  repeat do
    match ← (client.recv? 4096).block with
    | none => break
    | some chunk =>
      buf := buf ++ chunk
      let s := decodeBytes buf
      let parts := s.splitOn "\r\n\r\n"
      if parts.length > 1 then
        let headerSection := parts.head!
        let cl := parseContentLength headerSection
        let headerBytes := headerSection.toUTF8.size + 4
        if buf.size >= headerBytes + cl then break
  return decodeBytes buf

private def route (req : HttpRequest) (store : IO.Ref TodoStore) : IO HttpResponse := do
  let segments := req.path.splitOn "/"
  match req.method, segments with
  | "GET", ["", "todos"] =>
    let s ← store.get
    let todos := s.todos.map Todo.toJson
    return HttpResponse.ok (JsonValue.arr todos).toJsonString
  | "GET", ["", "todos", idStr] =>
    match idStr.toNat? with
    | none => return HttpResponse.badRequest
    | some id =>
      let s ← store.get
      match s.get id with
      | none => return HttpResponse.notFound
      | some t => return HttpResponse.ok t.toJson.toJsonString
  | "POST", ["", "todos"] =>
    match JsonValue.parse req.body with
    | none => return HttpResponse.badRequest "{\"error\": \"Invalid JSON\"}"
    | some json =>
      match json.getField? "title" >>= JsonValue.getStr? with
      | none => return HttpResponse.badRequest "{\"error\": \"Missing title\"}"
      | some title =>
        let s ← store.get
        let (s', todo) := s.create title
        store.set s'
        return HttpResponse.created todo.toJson.toJsonString
  | "PUT", ["", "todos", idStr] =>
    match idStr.toNat? with
    | none => return HttpResponse.badRequest
    | some id =>
      match JsonValue.parse req.body with
      | none => return HttpResponse.badRequest "{\"error\": \"Invalid JSON\"}"
      | some json =>
        let title := json.getField? "title" >>= JsonValue.getStr?
        let completed := json.getField? "completed" >>= JsonValue.getBool?
        let s ← store.get
        let (s', result) := s.update id title completed
        store.set s'
        match result with
        | none => return HttpResponse.notFound
        | some t => return HttpResponse.ok t.toJson.toJsonString
  | "DELETE", ["", "todos", idStr] =>
    match idStr.toNat? with
    | none => return HttpResponse.badRequest
    | some id =>
      let s ← store.get
      let (s', deleted) := s.delete id
      store.set s'
      if deleted then return HttpResponse.noContent
      else return HttpResponse.notFound
  | _, _ => return HttpResponse.notFound

private def handleConnection (client : Client) (store : IO.Ref TodoStore) : IO Unit := do
  let raw ← recvRequest client
  if raw.isEmpty then return
  match parseHttpRequest raw with
  | none =>
    let resp := HttpResponse.badRequest "{\"error\": \"Invalid HTTP request\"}"
    (client.send resp.toByteArray).block
  | some req =>
    let resp ← route req store
    (client.send resp.toByteArray).block
  client.shutdown.block

partial def startServer (port : UInt16) (store : IO.Ref TodoStore) : IO Unit := do
  let server ← Server.mk
  let addr : SocketAddress := .v4 { addr := IPv4Addr.ofParts 127 0 0 1, port }
  server.bind addr
  server.listen 128
  IO.println s!"Listening on 127.0.0.1:{port}"
  repeat do
    try
      let client ← server.accept.block
      handleConnection client store
    catch e =>
      IO.eprintln s!"Error: {e}"

end LeanTodoServer
