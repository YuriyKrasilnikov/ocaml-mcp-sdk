# OCaml MCP SDK

OCaml implementation of the [Model Context Protocol](https://modelcontextprotocol.io) (MCP 2025-03-26) for building MCP servers. Supports stdio and Streamable HTTP transports.

## Packages

| Package | Description |
|---------|-------------|
| `mcp-protocol` | Pure types and JSON-RPC codec. Zero IO dependencies. |
| `mcp-server-eio` | Server SDK with dispatch, session management, cancellation, progress. Includes stdio transport. |
| `mcp-http-eio` | Streamable HTTP transport with SSE, session management, resumability, origin validation. |

## Quick Start — Stdio

```ocaml
let () =
  let echo_tool = Mcp_server_eio.Tool_def.make
    ~name:"echo"
    ~description:"Returns the input text unchanged"
    ~schema:(Yojson.Safe.from_string
      {|{"type":"object","properties":{"text":{"type":"string"}},"required":["text"]}|})
    ~handler:(fun _ctx args ->
      match args with
      | Some (`Assoc fields) ->
        (match List.assoc_opt "text" fields with
         | Some (`String s) -> Ok [Mcp_protocol.Content.text s]
         | _ -> Error "missing 'text' argument")
      | _ -> Error "expected object arguments")
    ()
  in
  let server = Mcp_server_eio.Server.create
    ~name:"echo-server" ~version:"0.1.0"
    ~tools:[echo_tool] ()
  in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let reader = Eio.Buf_read.of_flow ~max_size:(10*1024*1024) (Eio.Stdenv.stdin env) in
  let recv () =
    try
      let line = Eio.Buf_read.line reader in
      match Mcp_server_eio.Framing.decode line with
      | Some json -> Mcp_server_eio.Transport.Message json
      | None -> Parse_error line
    with End_of_file -> Closed
  in
  let send json =
    Eio.Flow.copy_string
      (Mcp_server_eio.Framing.encode json) (Eio.Stdenv.stdout env);
    Ok ()
  in
  Mcp_server_eio.Stdio_loop.run ~sw ~server ~clock ~recv ~send ()
```

## Quick Start — HTTP

```ocaml
let () =
  (* same echo_tool and server as above *)
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let net = Eio.Stdenv.net env in
  let cohttp = Mcp_http_eio.Http_server.make
    ~server ~clock ~allowed_origins:["http://localhost:8080"]
  in
  let socket = Eio.Net.listen net
    ~sw:(Eio.Switch.run_protected Fun.id)
    ~backlog:128 ~reuse_addr:true
    (`Tcp (Eio.Net.Ipaddr.V4.loopback, 8080))
  in
  Cohttp_eio.Server.run socket cohttp
    ~on_error:(fun exn -> Eio.traceln "Error: %s" (Printexc.to_string exn))
```

## Handler Signature

All handlers receive a `Context.t` for sending notifications and checking cancellation:

```ocaml
let analyze_tool = Mcp_server_eio.Tool_def.make
  ~name:"analyze"
  ~schema:(Yojson.Safe.from_string {|{"type":"object"}|})
  ~handler:(fun ctx _args ->
    Mcp_server_eio.Context.report_progress ctx ~progress:0.5 ();
    Mcp_server_eio.Context.log ctx
      ~level:Mcp_protocol.Logging_level.Info
      ~data:(`String "analyzing...") ();
    if Mcp_server_eio.Context.is_cancelled ctx then
      Error "cancelled"
    else
      Ok [Mcp_protocol.Content.text "done"])
  ()
```

## Resources, Prompts, Completion

```ocaml
let server = Mcp_server_eio.Server.create
  ~name:"full-server" ~version:"1.0.0"
  ~tools:[echo_tool]
  ~resource_list:(fun _ctx _cursor ->
    ([{ Mcp_protocol.Resource.uri = "file:///data.txt";
        name = "data"; description = None;
        mime_type = Some "text/plain";
        annotations = None; size = None }], None))
  ~resource_read:(fun _ctx uri ->
    Ok [Mcp_protocol.Resource_contents.text ~uri "file contents"])
  ~prompt_list:(fun _ctx _cursor ->
    ([{ Mcp_protocol.Prompt.name = "greet";
        description = Some "Greeting";
        arguments = None }], None))
  ~prompt_get:(fun _ctx name _args ->
    if name = "greet" then
      Ok { Mcp_protocol.Prompt_get_result.description = Some "Greeting";
           messages = [{ role = "user";
                         content = Mcp_protocol.Content.text "Hello!" }];
           meta = None }
    else Error "unknown prompt")
  ~completion:(fun _ctx _ref _arg ->
    { Mcp_protocol.Completion_result.values = ["python"];
      total = Some 1; has_more = Some false })
  ~logging_set_level:(fun _ctx _level -> ())
  ()
```

## Hooks

Intercept tool calls and resource reads:

```ocaml
let hooks = { Mcp_server_eio.Server.default_hooks with
  before_tool_call = (fun _ctx name _args ->
    if name = "dangerous" then
      Error (Mcp_protocol.Error.invalid_params "forbidden")
    else Ok ());
  after_tool_call = (fun _ctx result -> result);
  filter_log = (fun log -> Some log);
}

let server = Mcp_server_eio.Server.create
  ~name:"guarded" ~version:"1.0.0"
  ~tools:[echo_tool] ~hooks ()
```

## Architecture

```
lib/
├── mcp-protocol/      Pure types + JSON-RPC codec
├── mcp-server-eio/    Server SDK + stdio transport
│   ├── Server.t         Config (stateless, shared)
│   ├── Session.t        Per-connection state
│   ├── Dispatch         Stateless request dispatch
│   ├── Lifecycle        State machine (Created → Initialized)
│   ├── Validate         Input validation (JSON Schema, URI, prompts)
│   ├── Router           Request → route mapping
│   ├── Context          Per-request context (progress, log, cancel)
│   ├── Cancel           Cancel scope registry
│   ├── Rate_limit       Token bucket rate limiter
│   └── Stdio_loop       Concurrent recv + dispatch with fibers
└── mcp-http-eio/      Streamable HTTP transport
    ├── Http_server      Cohttp_eio wrapper
    ├── Http_handler     POST/GET/DELETE/OPTIONS dispatch
    ├── Http_session     Session.t + notification stream + resume
    ├── Session_store    Thread-safe session registry
    ├── Origin           Origin header validation
    ├── Sse              SSE event formatting
    └── Resume           Per-stream event buffer with replay
```

Dependency direction: `mcp-http-eio → mcp-server-eio → mcp-protocol`. No cycles.

## Tests

410 behavioral tests across 3 packages:
- `mcp-protocol`: 128 tests (types roundtrip, codec, boundary, invariants)
- `mcp-server-eio`: 145 tests (dispatch, lifecycle, cancellation, multi-session)
- `mcp-http-eio`: 137 tests (HTTP handler, SSE, sessions, origin, resume)

```
dune runtest
```

## Dependencies

| Package | Purpose |
|---------|---------|
| [yojson](https://github.com/ocaml-community/yojson) | JSON serialization |
| [ppx_yojson_conv](https://github.com/janestreet/ppx_yojson_conv) | Derived JSON codecs |
| [jsonschema-validation](https://github.com/ahrefs/jsonschema-ocaml) | JSON Schema input validation |
| [eio](https://github.com/ocaml-multicore/eio) | Effects-based async IO |
| [cohttp-eio](https://github.com/mirage/ocaml-cohttp) | HTTP server |

## License

Apache-2.0
