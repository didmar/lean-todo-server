# lean-todo-server

A todo list REST API built entirely in Lean 4, using only standard library modules. No third-party packages, no FFI.

This is a proof of concept demonstrating Lean 4 as a backend language. The TCP server is built on top of `Std.Internal.IO.Async.TCP` (libuv-backed async sockets) with a hand-written HTTP parser and a minimal JSON implementation.

## Prerequisites

Install [elan](https://github.com/leanprover/elan) (the Lean version manager):

```sh
curl -sSf https://raw.githubusercontent.com/leanprover/elan/master/elan-init.sh | sh
```

The correct Lean toolchain (v4.25.0) is pinned in `lean-toolchain` and will be installed automatically on first build.

## Build & Run

```sh
lake build
lake exe lean-todo-server
```

The server listens on `http://127.0.0.1:8080`.

## API

All endpoints accept and return JSON. The store is in-memory and resets on restart.

| Method | Path | Description |
|--------|------|-------------|
| `GET` | `/todos` | List all todos |
| `GET` | `/todos/:id` | Get a todo by ID |
| `POST` | `/todos` | Create a todo |
| `PUT` | `/todos/:id` | Update a todo |
| `DELETE` | `/todos/:id` | Delete a todo |

### Examples

```sh
# Create
curl -X POST http://localhost:8080/todos -d '{"title":"Buy milk"}'
# {"id": 1, "title": "Buy milk", "completed": false}

# List
curl http://localhost:8080/todos

# Get
curl http://localhost:8080/todos/1

# Update
curl -X PUT http://localhost:8080/todos/1 -d '{"completed":true}'

# Delete
curl -X DELETE http://localhost:8080/todos/1
```

## Project Structure

```
Main.lean                 Entry point
LeanTodoServer/
  Json.lean               JSON value type, recursive-descent parser, serializer
  Http.lean               HTTP request/response types, parser, wire-format serializer
  Todo.lean               Todo model and in-memory CRUD store (IO.Ref)
  Server.lean             TCP accept loop, router, request handlers
```

## Design Notes

- **Stdlib only** -- the TCP layer uses `Std.Internal.IO.Async.TCP.Socket` which wraps libuv. HTTP parsing and JSON are implemented from scratch since no server or parser ships in the standard library.
- **Sequential request handling** -- one connection at a time, `Connection: close` after each response.
- **Async via `.block`** -- the socket API is async (`Async` monad); each operation is blocked back into `IO` for a simple synchronous flow.
