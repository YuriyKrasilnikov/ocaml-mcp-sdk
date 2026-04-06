# OCaml MCP SDK

An OCaml implementation of the [Model Context Protocol](https://modelcontextprotocol.io) (MCP 2025-03-26) for building MCP servers. Implements 78 of 79 specification requirements across stdio and Streamable HTTP transports.

## Quick Start

```ocaml
let echo_tool = Mcp_sdk.Tool_def.make
  ~name:"echo"
  ~description:"Returns the input text unchanged"
  ~schema:(Yojson.Safe.from_string
    {|{"type":"object","properties":{"text":{"type":"string"}},"required":["text"]}|})
  ~handler:(fun _notify _peer args ->
    match args with
    | Some (`Assoc fields) ->
      (match List.assoc_opt "text" fields with
       | Some (`String s) -> Ok [Mcp_protocol.Content.text s]
       | _ -> Error "missing 'text' argument")
    | _ -> Error "expected object arguments")
  ()

let () =
  let server = Mcp_sdk.Server.create
    ~name:"echo-server" ~version:"0.1.0"
    ~tools:[echo_tool] ()
  in
  let transport = Mcp_transport.Stdio.create ~ic:stdin ~oc:stdout in
  let read () = Mcp_transport.Stdio.recv transport in
  let write json = Mcp_transport.Stdio.send transport json in
  Mcp_sdk.Run.run ~server ~read ~write ()
```

## Use with Claude Code

Add to your project's `.mcp.json`:

```json
{
  "mcpServers": {
    "echo": {
      "command": "/path/to/echo_server"
    }
  }
}
```

## Handler Signature

All handlers receive `notify` for sending notifications and `peer` for server-to-client requests:

```ocaml
(* notify : Yojson.Safe.t -> unit — send progress, logging, etc. *)
(* peer : Mcp_sdk.Peer.t option — None for stdio, Some for HTTP *)

let analyze_tool = Mcp_sdk.Tool_def.make
  ~name:"analyze"
  ~schema:(Yojson.Safe.from_string {|{"type":"object"}|})
  ~handler:(fun notify _peer _args ->
    notify (Mcp_protocol.Progress.yojson_of_notification
      { token = Mcp_protocol.Id.Int 1;
        progress = 0.5; total = Some 1.0;
        message = Some "halfway" });
    Ok [Mcp_protocol.Content.text "done"])
  ()
```

## Resources, Prompts, Completion, Logging

```ocaml
let server = Mcp_sdk.Server.create
  ~name:"full-server" ~version:"1.0.0"
  ~tools:[echo_tool; analyze_tool]
  ~resource_list:(fun _notify _peer _cursor ->
    ([{ Mcp_protocol.Resource.uri = "file:///data.txt";
        name = "data"; description = None; mime_type = Some "text/plain" }], None))
  ~resource_read:(fun _notify _peer uri ->
    if uri = "file:///data.txt"
    then Ok [Mcp_protocol.Resource_contents.text ~uri "contents"]
    else Error "not found")
  ~prompt_list:(fun _notify _peer _cursor ->
    ([{ Mcp_protocol.Prompt.name = "greet";
        description = Some "Greeting"; arguments = None }], None))
  ~prompt_get:(fun _notify _peer name _args ->
    if name = "greet"
    then Ok { Mcp_protocol.Prompt_get_result.description = Some "Greeting";
              messages = [{ role = "user"; content = Mcp_protocol.Content.text "Hello!" }];
              meta = None }
    else Error "unknown prompt")
  ~completion:(fun _notify _peer _ref _arg ->
    { Mcp_protocol.Completion_result.values = ["python"]; total = Some 1; has_more = Some false })
  ~logging_set_level:(fun _notify _peer _level -> ())
  ()
```

## Streamable HTTP Transport

Real-time SSE streaming via Expert mode with chunked transfer encoding. Each `notify` call flushes immediately to the client.

```ocaml
let () =
  Mcp_transport_http.run ~env
    ~dispatch:(Mcp_sdk.Dispatch.handle server)
    ~port:8080
    ~stateful:true
    ~allowed_origins:["https://myapp.com"]
    ~auth:(fun request ->
      match Http.Header.get request.Http.Request.headers "authorization" with
      | Some s when String.length s > 7 -> true
      | _ -> false)
    ~request_timeout:30.0
    ~rate_limit:100
    ~notify_rate_limit:50
    ~on_get_stream:(fun ~push ~close ->
      (* push sends SSE events to client GET stream *)
      ignore push; ignore close)
    ()
```

Features:
- POST requests → SSE with chunked encoding, real-time streaming
- GET → SSE push stream for server-initiated messages
- Session management with `Mcp-Session-Id` headers
- Origin validation (DNS rebinding protection)
- Authentication hook (401 + `WWW-Authenticate: Bearer`)
- Per-session request rate limiting (429)
- Per-session notification rate limiting
- Request timeouts with progress reset
- SSE event IDs with resumability (Last-Event-ID replay)
- Response guard on GET stream (MUST NOT send responses)

## Lifecycle

The SDK enforces the MCP initialization lifecycle:

- Before `notifications/initialized`: only `ping` and `logging/setLevel` accepted
- After `notifications/initialized`: all methods dispatched normally
- Server-to-client requests (`Peer`) available only after initialization

## Architecture

```
ocaml-mcp-sdk/
├── lib/
│   ├── mcp-protocol/        Pure types + bidirectional JSON-RPC codec
│   ├── mcp-transport/       Transport.S module type, NDJSON, Stdio
│   ├── mcp-sdk/             Server, Dispatch, Run, Peer, Log_filter,
│   │                        Subscriptions, Notify_helpers
│   └── mcp-transport-http/  SSE, Session, Origin, Rate_limiter,
│                            Resumability, Session_store, Http_server
└── test/                    240 tests
```

Dependency direction:

```
mcp-transport-http → mcp-sdk → mcp-protocol
                             → mcp-transport → mcp-protocol
```

- **mcp-protocol** — pure types and codec, zero IO
- **mcp-transport** — transport interface and stdio implementation
- **mcp-sdk** — server configuration, request dispatch, message loop
- **mcp-transport-http** — Streamable HTTP with SSE (eio + cohttp-eio)

## Specification Coverage

78 of 79 requirements from MCP 2025-03-26 implemented. The remaining item is OAuth 2.1 authorization (OPTIONAL, planned as separate package).

## Dependencies

| Package | Purpose |
|---------|---------|
| [yojson](https://github.com/ocaml-community/yojson) | JSON serialization |
| [ppx_yojson_conv](https://github.com/janestreet/ppx_yojson_conv) | Derived JSON codecs |
| [eio](https://github.com/ocaml-multicore/eio) | Effects-based IO (HTTP transport only) |
| [cohttp-eio](https://github.com/mirage/ocaml-cohttp) | HTTP server (HTTP transport only) |

The `mcp-protocol`, `mcp-transport`, and `mcp-sdk` packages have no eio dependency. Only `mcp-transport-http` requires OCaml >= 5.2 and eio.

## License

Apache-2.0
