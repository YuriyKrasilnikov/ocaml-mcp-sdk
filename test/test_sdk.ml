(* Tests for mcp-sdk: dispatch, run, lifecycle *)

open Mcp_sdk
open Mcp_protocol

(* ── Test tools ──────────────────────────────────────────── *)

let echo_tool = Tool_def.make
  ~name:"echo" ~description:"Returns input text"
  ~schema:(Yojson.Safe.from_string {|{"type":"object","properties":{"text":{"type":"string"}}}|})
  ~handler:(fun _notify _peer args ->
    match args with
    | Some (`Assoc fields) ->
      (match List.assoc_opt "text" fields with
       | Some (`String s) -> Ok [Content.text s]
       | _ -> Error "missing text")
    | _ -> Error "expected object")
  ()

let progress_tool = Tool_def.make
  ~name:"slow" ~description:"Sends progress"
  ~schema:(Yojson.Safe.from_string {|{"type":"object"}|})
  ~handler:(fun notify _peer _args ->
    notify (Progress.yojson_of_notification
      { token = Id.Int 1; progress = 0.5; total = Some 1.0; message = Some "halfway" });
    Ok [Content.text "done"])
  ()

let test_server = Server.create
  ~name:"test" ~version:"0.1.0"
  ~tools:[echo_tool; progress_tool]
  ~resource_list:(fun _notify _peer _cursor -> ([
    { Resource.uri = "file:///a"; name = "a"; description = None; mime_type = None }
  ], None))
  ~resource_read:(fun _notify _peer uri ->
    if uri = "file:///a" then Ok [Resource_contents.text ~uri "hello"]
    else Error "not found")
  ~resource_templates:(fun _notify _peer _cursor -> ([
    { Resource_template.uri_template = "file:///{path}"; name = "Files";
      description = None; mime_type = None }
  ], None))
  ~resource_subscribe:(fun _notify _peer _uri -> ())
  ~resource_unsubscribe:(fun _notify _peer _uri -> ())
  ~prompt_list:(fun _notify _peer _cursor -> ([
    { Prompt.name = "greet"; description = Some "Greeting"; arguments = None }
  ], None))
  ~prompt_get:(fun _notify _peer name _args ->
    if name = "greet" then
      Ok { Prompt_get_result.description = Some "Greeting";
           messages = [{ Prompt_message.role = "user"; content = Content.text "Hello!" }];
           meta = None }
    else Error "not found")
  ~completion:(fun _notify _peer _ref _arg ->
    { Completion_result.values = ["python"; "pytorch"]; total = Some 10; has_more = Some true })
  ~logging_set_level:(fun _notify _peer level ->
    ignore (Logging_level.to_string level))
  ()

let noop_notify = fun (_ : Yojson.Safe.t) -> ()

(* ══════════════════════════════════════════════════════════════ *)
(* Dispatch                                                      *)
(* ══════════════════════════════════════════════════════════════ *)

let dispatch method_json =
  let json = Yojson.Safe.from_string method_json in
  match Codec.decode json with
  | Ok (Codec.Request (id, method_)) ->
    Dispatch.handle test_server ~notify:noop_notify id method_
  | _ -> Alcotest.fail "decode failed"

(* Happy path *)
let test_dispatch_initialize () =
  match dispatch {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|} with
  | Some (`Assoc f) -> Alcotest.(check bool) "result" true (List.mem_assoc "result" f)
  | _ -> Alcotest.fail "expected response"

let test_dispatch_ping () =
  match dispatch {|{"jsonrpc":"2.0","id":1,"method":"ping"}|} with
  | Some (`Assoc f) -> Alcotest.(check bool) "result" true (List.mem_assoc "result" f)
  | _ -> Alcotest.fail "expected response"

let test_dispatch_tools_list () =
  match dispatch {|{"jsonrpc":"2.0","id":2,"method":"tools/list"}|} with
  | Some (`Assoc f) ->
    (match List.assoc_opt "result" f with
     | Some (`Assoc rf) ->
       (match List.assoc_opt "tools" rf with
        | Some (`List tools) -> Alcotest.(check int) "2 tools" 2 (List.length tools)
        | _ -> Alcotest.fail "tools") | _ -> Alcotest.fail "result")
  | _ -> Alcotest.fail "response"

let test_dispatch_tools_call () =
  match dispatch {|{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"echo","arguments":{"text":"hello"}}}|} with
  | Some (`Assoc f) ->
    (match List.assoc_opt "result" f with
     | Some (`Assoc rf) ->
       (match List.assoc_opt "content" rf with
        | Some (`List [c]) ->
          (match c with `Assoc cf ->
            (match List.assoc_opt "text" cf with Some (`String "hello") -> () | _ -> Alcotest.fail "text")
           | _ -> Alcotest.fail "obj") | _ -> Alcotest.fail "content") | _ -> Alcotest.fail "result")
  | _ -> Alcotest.fail "response"

(* Negative *)
let test_dispatch_unknown_tool () =
  match dispatch {|{"jsonrpc":"2.0","id":4,"method":"tools/call","params":{"name":"nope"}}|} with
  | Some (`Assoc f) -> Alcotest.(check bool) "error" true (List.mem_assoc "error" f)
  | _ -> Alcotest.fail "error"

let test_dispatch_unknown_method () =
  match dispatch {|{"jsonrpc":"2.0","id":99,"method":"future/method"}|} with
  | Some (`Assoc f) -> Alcotest.(check bool) "error" true (List.mem_assoc "error" f)
  | _ -> Alcotest.fail "error"

let test_dispatch_resources_list () =
  match dispatch {|{"jsonrpc":"2.0","id":5,"method":"resources/list"}|} with
  | Some (`Assoc f) ->
    (match List.assoc_opt "result" f with
     | Some (`Assoc rf) -> Alcotest.(check bool) "resources" true (List.mem_assoc "resources" rf)
     | _ -> Alcotest.fail "result") | _ -> Alcotest.fail "response"

let test_dispatch_prompts_get () =
  match dispatch {|{"jsonrpc":"2.0","id":6,"method":"prompts/get","params":{"name":"greet"}}|} with
  | Some (`Assoc f) ->
    (match List.assoc_opt "result" f with
     | Some (`Assoc rf) -> Alcotest.(check bool) "messages" true (List.mem_assoc "messages" rf)
     | _ -> Alcotest.fail "result") | _ -> Alcotest.fail "response"

let test_dispatch_completion () =
  match dispatch {|{"jsonrpc":"2.0","id":7,"method":"completion/complete","params":{"ref":{"type":"ref/prompt","name":"greet"},"argument":{"name":"x","value":"y"}}}|} with
  | Some (`Assoc f) ->
    (match List.assoc_opt "result" f with
     | Some (`Assoc rf) -> Alcotest.(check bool) "completion" true (List.mem_assoc "completion" rf)
     | _ -> Alcotest.fail "result") | _ -> Alcotest.fail "response"

let test_dispatch_logging () =
  match dispatch {|{"jsonrpc":"2.0","id":8,"method":"logging/setLevel","params":{"level":"error"}}|} with
  | Some (`Assoc f) -> Alcotest.(check bool) "result" true (List.mem_assoc "result" f)
  | _ -> Alcotest.fail "response"

(* Notify reaches handler *)
let test_dispatch_notify () =
  let collected = ref [] in
  let notify json = collected := json :: !collected in
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"slow"}}|} in
  (match Codec.decode json with
   | Ok (Codec.Request (id, method_)) -> ignore (Dispatch.handle test_server ~notify id method_)
   | _ -> Alcotest.fail "decode");
  Alcotest.(check int) "one progress" 1 (List.length !collected)

(* Idempotent *)
let test_dispatch_idempotent () =
  let r1 = dispatch {|{"jsonrpc":"2.0","id":1,"method":"tools/list"}|} |> Option.map Yojson.Safe.to_string in
  let r2 = dispatch {|{"jsonrpc":"2.0","id":1,"method":"tools/list"}|} |> Option.map Yojson.Safe.to_string in
  Alcotest.(check (option string)) "same" r1 r2

(* ══════════════════════════════════════════════════════════════ *)
(* Run (stdio simulation)                                        *)
(* ══════════════════════════════════════════════════════════════ *)

let run_on_input ~server input_lines =
  let lines = ref input_lines in
  let results = ref [] in
  let read () =
    match !lines with
    | [] -> Mcp_transport.Transport.Closed
    | hd :: tl ->
      lines := tl;
      (try Mcp_transport.Transport.Message (Yojson.Safe.from_string hd)
       with _ -> Mcp_transport.Transport.Parse_error ("bad: " ^ hd))
  in
  let write json = results := json :: !results; Ok () in
  Run.run ~server ~read ~write ();
  List.rev !results

let init_msg = {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|}
let initialized_msg = {|{"jsonrpc":"2.0","method":"notifications/initialized"}|}

(* Happy: full sequence *)
let test_run_full () =
  let responses = run_on_input ~server:test_server [
    init_msg; initialized_msg;
    {|{"jsonrpc":"2.0","id":2,"method":"tools/list"}|};
    {|{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"echo","arguments":{"text":"hi"}}}|};
  ] in
  Alcotest.(check int) "3 responses" 3 (List.length responses)

(* Lifecycle: request before initialized → error *)
let test_run_before_initialized () =
  let responses = run_on_input ~server:test_server [
    init_msg;
    {|{"jsonrpc":"2.0","id":2,"method":"tools/list"}|};
  ] in
  Alcotest.(check int) "2 responses" 2 (List.length responses);
  match List.nth responses 1 with
  | `Assoc f -> Alcotest.(check bool) "error" true (List.mem_assoc "error" f)
  | _ -> Alcotest.fail "error"

(* Lifecycle: ping before initialized → OK *)
let test_run_ping_before_init () =
  let responses = run_on_input ~server:test_server [
    init_msg;
    {|{"jsonrpc":"2.0","id":2,"method":"ping"}|};
  ] in
  Alcotest.(check int) "2 responses" 2 (List.length responses);
  match List.nth responses 1 with
  | `Assoc f -> Alcotest.(check bool) "result" true (List.mem_assoc "result" f)
  | _ -> Alcotest.fail "result"

(* Lifecycle: after initialized → all OK *)
let test_run_after_initialized () =
  let responses = run_on_input ~server:test_server [
    init_msg; initialized_msg;
    {|{"jsonrpc":"2.0","id":2,"method":"tools/list"}|};
  ] in
  Alcotest.(check int) "2 responses" 2 (List.length responses);
  match List.nth responses 1 with
  | `Assoc f -> Alcotest.(check bool) "result" true (List.mem_assoc "result" f)
  | _ -> Alcotest.fail "result"

(* Notification silent *)
let test_run_notification_silent () =
  let responses = run_on_input ~server:test_server [
    init_msg; initialized_msg;
  ] in
  Alcotest.(check int) "1 response" 1 (List.length responses)

(* Parse error → error response *)
let test_run_parse_error () =
  let responses = run_on_input ~server:test_server ["not json"] in
  Alcotest.(check int) "1 response" 1 (List.length responses);
  match List.hd responses with
  | `Assoc f -> Alcotest.(check bool) "error" true (List.mem_assoc "error" f)
  | _ -> Alcotest.fail "error"

(* Closed → exit *)
let test_run_closed () =
  let responses = run_on_input ~server:test_server [] in
  Alcotest.(check int) "0 responses" 0 (List.length responses)

(* Send failure → exit *)
let test_run_send_failure () =
  let lines = ref [{|{"jsonrpc":"2.0","id":1,"method":"ping"}|}; {|{"jsonrpc":"2.0","id":2,"method":"ping"}|}] in
  let call_count = ref 0 in
  let read () = match !lines with
    | [] -> Mcp_transport.Transport.Closed
    | hd :: tl -> lines := tl; Mcp_transport.Transport.Message (Yojson.Safe.from_string hd) in
  let write _json = incr call_count; Error "broken" in
  Run.run ~server:test_server ~read ~write ();
  Alcotest.(check int) "1 write" 1 !call_count

(* Idempotent *)
let test_run_idempotent () =
  let input = [init_msg; initialized_msg; {|{"jsonrpc":"2.0","id":2,"method":"tools/list"}|}] in
  let r1 = run_on_input ~server:test_server input |> List.map Yojson.Safe.to_string in
  let r2 = run_on_input ~server:test_server input |> List.map Yojson.Safe.to_string in
  Alcotest.(check (list string)) "same" r1 r2

(* ── Dispatch: boundary/equivalence/combinatorial ─────────── *)

(* Boundary: handler exception → isError *)
let throwing_tool = Tool_def.make
  ~name:"throws" ~description:"Throws"
  ~schema:(Yojson.Safe.from_string {|{"type":"object"}|})
  ~handler:(fun _notify _peer _args -> failwith "boom")
  ()

let test_dispatch_handler_exception () =
  let s = Server.create ~name:"t" ~version:"0" ~tools:[throwing_tool] () in
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"throws"}}|} in
  match Codec.decode json with
  | Ok (Codec.Request (id, m)) ->
    (match Dispatch.handle s ~notify:noop_notify id m with
     | Some (`Assoc f) ->
       (match List.assoc_opt "result" f with
        | Some (`Assoc rf) ->
          Alcotest.(check bool) "isError" true
            (List.assoc_opt "isError" rf = Some (`Bool true))
        | _ -> Alcotest.fail "result")
     | _ -> Alcotest.fail "response")
  | _ -> Alcotest.fail "decode"

(* Boundary: tools/call no args → error in content *)
let test_dispatch_no_args () =
  match dispatch {|{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"echo"}}|} with
  | Some (`Assoc f) ->
    (match List.assoc_opt "result" f with
     | Some (`Assoc rf) ->
       Alcotest.(check bool) "isError" true
         (List.assoc_opt "isError" rf = Some (`Bool true))
     | _ -> Alcotest.fail "result")
  | _ -> Alcotest.fail "response"

(* Boundary: no handler configured → method not found *)
let test_dispatch_no_handler () =
  let s = Server.create ~name:"t" ~version:"0" ~tools:[] () in
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":1,"method":"resources/list"}|} in
  match Codec.decode json with
  | Ok (Codec.Request (id, m)) ->
    (match Dispatch.handle s ~notify:noop_notify id m with
     | Some (`Assoc f) -> Alcotest.(check bool) "error" true (List.mem_assoc "error" f)
     | _ -> Alcotest.fail "error")
  | _ -> Alcotest.fail "decode"

(* Equivalence: all methods through run *)
let test_run_all_methods () =
  let responses = run_on_input ~server:test_server [
    init_msg; initialized_msg;
    {|{"jsonrpc":"2.0","id":2,"method":"ping"}|};
    {|{"jsonrpc":"2.0","id":3,"method":"tools/list"}|};
    {|{"jsonrpc":"2.0","id":4,"method":"tools/call","params":{"name":"echo","arguments":{"text":"x"}}}|};
    {|{"jsonrpc":"2.0","id":5,"method":"resources/list"}|};
    {|{"jsonrpc":"2.0","id":6,"method":"resources/read","params":{"uri":"file:///a"}}|};
    {|{"jsonrpc":"2.0","id":7,"method":"resources/templates/list"}|};
    {|{"jsonrpc":"2.0","id":8,"method":"prompts/list"}|};
    {|{"jsonrpc":"2.0","id":9,"method":"prompts/get","params":{"name":"greet"}}|};
    {|{"jsonrpc":"2.0","id":10,"method":"completion/complete","params":{"ref":{"type":"ref/prompt","name":"greet"},"argument":{"name":"x","value":"y"}}}|};
    {|{"jsonrpc":"2.0","id":11,"method":"logging/setLevel","params":{"level":"info"}}|};
  ] in
  (* init + 10 requests = 11 responses *)
  Alcotest.(check int) "11 responses" 11 (List.length responses);
  (* all have result, none have error *)
  List.iter (fun r ->
    match r with
    | `Assoc f -> Alcotest.(check bool) "has result" true (List.mem_assoc "result" f)
    | _ -> Alcotest.fail "object"
  ) responses

(* Combinatorial: mixed requests + notifications + errors *)
let test_run_mixed () =
  let responses = run_on_input ~server:test_server [
    init_msg; initialized_msg;
    "bad json";
    {|{"jsonrpc":"2.0","id":2,"method":"ping"}|};
    {|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":1}}|};
    {|{"jsonrpc":"2.0","id":3,"method":"tools/list"}|};
  ] in
  (* init + parse_error + ping + tools/list = 4 *)
  Alcotest.(check int) "4 responses" 4 (List.length responses)

(* ── HTTP: additional tests ──────────────────────────────── *)

(* ══════════════════════════════════════════════════════════════ *)
(* Runner                                                        *)
(* ══════════════════════════════════════════════════════════════ *)

let () =
  Alcotest.run "mcp-sdk" [
    "dispatch", [
      Alcotest.test_case "initialize" `Quick test_dispatch_initialize;
      Alcotest.test_case "ping" `Quick test_dispatch_ping;
      Alcotest.test_case "tools/list" `Quick test_dispatch_tools_list;
      Alcotest.test_case "tools/call" `Quick test_dispatch_tools_call;
      Alcotest.test_case "unknown tool" `Quick test_dispatch_unknown_tool;
      Alcotest.test_case "unknown method" `Quick test_dispatch_unknown_method;
      Alcotest.test_case "resources/list" `Quick test_dispatch_resources_list;
      Alcotest.test_case "prompts/get" `Quick test_dispatch_prompts_get;
      Alcotest.test_case "completion" `Quick test_dispatch_completion;
      Alcotest.test_case "logging" `Quick test_dispatch_logging;
      Alcotest.test_case "notify" `Quick test_dispatch_notify;
      Alcotest.test_case "idempotent" `Quick test_dispatch_idempotent;
      Alcotest.test_case "handler exception" `Quick test_dispatch_handler_exception;
      Alcotest.test_case "no args" `Quick test_dispatch_no_args;
      Alcotest.test_case "no handler" `Quick test_dispatch_no_handler;
    ];
    "run", [
      Alcotest.test_case "full sequence" `Quick test_run_full;
      Alcotest.test_case "before initialized" `Quick test_run_before_initialized;
      Alcotest.test_case "ping before init" `Quick test_run_ping_before_init;
      Alcotest.test_case "after initialized" `Quick test_run_after_initialized;
      Alcotest.test_case "notification silent" `Quick test_run_notification_silent;
      Alcotest.test_case "parse error" `Quick test_run_parse_error;
      Alcotest.test_case "closed" `Quick test_run_closed;
      Alcotest.test_case "send failure" `Quick test_run_send_failure;
      Alcotest.test_case "idempotent" `Quick test_run_idempotent;
      Alcotest.test_case "all methods" `Quick test_run_all_methods;
      Alcotest.test_case "mixed" `Quick test_run_mixed;
    ];
  ]
