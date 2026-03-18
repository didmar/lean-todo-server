namespace LeanTodoServer

/-- Convert a ByteArray to a String (byte-by-byte, correct for ASCII). -/
def decodeBytes (bytes : ByteArray) : String :=
  bytes.data.foldl (fun s b => s.push (Char.ofNat b.toNat)) ""

/-- An HTTP request. -/
structure HttpRequest where
  method : String
  path : String
  headers : List (String × String)
  body : String
  deriving Inhabited

namespace HttpRequest

/-- Look up a header value (case-insensitive). -/
def getHeader (r : HttpRequest) (key : String) : Option String :=
  (r.headers.find? fun (k, _) => k.toLower == key.toLower).map Prod.snd

end HttpRequest

/-- An HTTP response. -/
structure HttpResponse where
  status : Nat
  statusText : String
  headers : List (String × String)
  body : String
  deriving Inhabited

namespace HttpResponse

/-- Serialize the response to bytes in HTTP wire format. -/
def toByteArray (r : HttpResponse) : ByteArray :=
  let statusLine := s!"HTTP/1.1 {r.status} {r.statusText}\r\n"
  let hdrs := r.headers.foldl (fun acc (k, v) => acc ++ s!"{k}: {v}\r\n") ""
  let cl := s!"Content-Length: {r.body.toUTF8.size}\r\n"
  let conn := "Connection: close\r\n"
  (statusLine ++ hdrs ++ cl ++ conn ++ "\r\n" ++ r.body).toUTF8

def ok (body : String) (contentType := "application/json") : HttpResponse :=
  { status := 200, statusText := "OK"
    headers := [("Content-Type", contentType)], body }

def created (body : String) (contentType := "application/json") : HttpResponse :=
  { status := 201, statusText := "Created"
    headers := [("Content-Type", contentType)], body }

def noContent : HttpResponse :=
  { status := 204, statusText := "No Content", headers := [], body := "" }

def notFound (body := "{\"error\": \"Not Found\"}") : HttpResponse :=
  { status := 404, statusText := "Not Found"
    headers := [("Content-Type", "application/json")], body }

def badRequest (body := "{\"error\": \"Bad Request\"}") : HttpResponse :=
  { status := 400, statusText := "Bad Request"
    headers := [("Content-Type", "application/json")], body }

end HttpResponse

/-- Parse a raw HTTP request string into an HttpRequest. -/
def parseHttpRequest (raw : String) : Option HttpRequest := do
  let parts := raw.splitOn "\r\n\r\n"
  let headerSection ← parts.head?
  let body := String.intercalate "\r\n\r\n" (parts.drop 1)
  let lines := headerSection.splitOn "\r\n"
  let requestLine ← lines.head?
  let reqParts := requestLine.splitOn " "
  match reqParts with
  | method :: path :: _ =>
    let headers := (lines.drop 1).filterMap fun line =>
      let colonIdx := line.posOf ':'
      if colonIdx.byteIdx < line.endPos.byteIdx then
        let key := String.Pos.Raw.extract line ⟨0⟩ colonIdx
        let value := (String.Pos.Raw.extract line (String.Pos.Raw.next line colonIdx) line.endPos).trim
        some (key, value)
      else none
    pure { method, path, headers, body }
  | _ => none

end LeanTodoServer
