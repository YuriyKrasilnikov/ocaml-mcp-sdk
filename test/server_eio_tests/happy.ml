open Mcp_protocol
open Mcp_server_eio
open Helpers

let test_ping () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"ping"}|} in
  match r with
  | Some (`Assoc fields) ->
    (match List.assoc_opt "result" fields with
     | Some (`Assoc []) -> ()
     | _ -> Alcotest.fail "ping should return empty result")
  | _ -> Alcotest.fail "no response"

let test_tools_list () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/list"}|} in
  match get_result_field "tools" r with
  | Some (`List tools) ->
    Alcotest.(check int) "one tool" 1 (List.length tools)
  | _ -> Alcotest.fail "expected tools list"

let test_tools_call () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"hello"}}}|} in
  match get_result_field "content" r with
  | Some (`List [(`Assoc content_fields)]) ->
    (match List.assoc_opt "text" content_fields with
     | Some (`String "hello") -> ()
     | _ -> Alcotest.fail "wrong content text")
  | _ -> Alcotest.fail "expected content"

let test_resources_list () =
  let resource_list _ctx _cursor =
    ([{ Resource.uri = "file:///x"; name = "x"; description = None;
        mime_type = None; annotations = None; size = None }], None) in
  let p = make_dispatch ~resource_list () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/list"}|} in
  match get_result_field "resources" r with
  | Some (`List [_]) -> ()
  | _ -> Alcotest.fail "expected one resource"

let test_resources_read () =
  let resource_read _ctx uri =
    Ok [Resource_contents.text ~uri "content"] in
  let p = make_dispatch ~resource_read () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/read","params":{"uri":"file:///x"}}|} in
  match get_result_field "contents" r with
  | Some (`List [_]) -> ()
  | _ -> Alcotest.fail "expected contents"

let test_resources_templates_list () =
  let resource_templates _ctx _cursor =
    ([{ Resource_template.uri_template = "file:///{path}"; name = "files";
        description = None; mime_type = None; annotations = None }], None) in
  let p = make_dispatch ~resource_templates () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/templates/list"}|} in
  match get_result_field "resourceTemplates" r with
  | Some (`List [_]) -> ()
  | _ -> Alcotest.fail "expected templates"

let test_prompts_list () =
  let prompt_list _ctx _cursor =
    ([{ Prompt.name = "greet"; description = Some "hi"; arguments = None }], None) in
  let p = make_dispatch ~prompt_list () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"prompts/list"}|} in
  match get_result_field "prompts" r with
  | Some (`List [_]) -> ()
  | _ -> Alcotest.fail "expected prompts"

let test_prompts_get () =
  let prompt_get _ctx name _args =
    if name = "greet" then
      Ok { Prompt_get_result.description = Some "hi";
           messages = [{ Prompt_message.role = "user"; content = Content.text "hello" }];
           meta = None }
    else Error "unknown" in
  let prompt_list _ctx _cursor =
    ([{ Prompt.name = "greet"; description = Some "hi"; arguments = None }], None) in
  let p = make_dispatch ~prompt_list ~prompt_get () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"prompts/get","params":{"name":"greet"}}|} in
  match get_result_field "messages" r with
  | Some (`List [_]) -> ()
  | _ -> Alcotest.fail "expected messages"

let test_completion () =
  let completion _ctx _ref _arg =
    { Completion_result.values = ["python"]; total = Some 1; has_more = Some false } in
  let p = make_dispatch ~completion () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"completion/complete","params":{"ref":{"type":"ref/prompt","name":"x"},"argument":{"name":"lang","value":"py"}}}|} in
  match get_result_field "completion" r with
  | Some (`Assoc _) -> ()
  | _ -> Alcotest.fail "expected completion"

let test_logging_set_level () =
  let level_set = ref false in
  let logging_set_level _ctx _level = level_set := true in
  let p = make_dispatch ~logging_set_level () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"logging/setLevel","params":{"level":"info"}}|} in
  Alcotest.(check bool) "not error" false (is_error_response r);
  Alcotest.(check bool) "handler called" true !level_set

let test_init_capabilities () =
  let p = make_dispatch ~tools:[make_echo_tool ()] () in
  let r = send p
    {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|} in
  match get_result_field "capabilities" r with
  | Some (`Assoc caps) ->
    Alcotest.(check bool) "has tools" true (List.mem_assoc "tools" caps)
  | _ -> Alcotest.fail "expected capabilities"

let test_progress_notification () =
  let p = make_dispatch ~tools:[make_progress_tool ()] () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"progress_tool","_meta":{"progressToken":42}}}|} in
  Alcotest.(check bool) "has progress" true (count_notifications "notifications/progress" >= 1)

let test_log_notification () =
  let handler (ctx : Context.t) _args =
    Context.log ctx ~level:Logging_level.Info ~data:(`String "test log") ();
    Ok [Content.text "ok"] in
  let tool = Tool_def.make ~name:"logger" ~schema:(json {|{"type":"object"}|}) ~handler () in
  let p = make_dispatch ~tools:[tool] () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"logger"}}|} in
  Alcotest.(check bool) "has log" true (count_notifications "notifications/message" >= 1)

let test_batch () =
  let p = make_dispatch () in
  init_sequence p;
  let batch = json {|[{"jsonrpc":"2.0","id":10,"method":"ping"},{"jsonrpc":"2.0","id":11,"method":"tools/list"}]|} in
  let r = send_json p batch in
  match r with
  | Some (`List [_; _]) -> ()
  | _ -> Alcotest.fail "expected batch response with 2 elements"

let test_init_version () =
  let p = make_dispatch () in
  let r = send p
    {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|} in
  match get_result_field "protocolVersion" r with
  | Some (`String "2025-03-26") -> ()
  | _ -> Alcotest.fail "expected version 2025-03-26"

let test_subscribe_response () =
  let resource_subscribe _ctx _uri = () in
  let resource_read _ctx uri = Ok [Resource_contents.text ~uri "data"] in
  let p = make_dispatch ~resource_subscribe ~resource_read () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/subscribe","params":{"uri":"file:///x"}}|} in
  Alcotest.(check bool) "not error" false (is_error_response r);
  match r with
  | Some (`Assoc fields) ->
    (match List.assoc_opt "result" fields with
     | Some (`Assoc []) -> ()
     | _ -> Alcotest.fail "expected empty result")
  | _ -> Alcotest.fail "no response"

let test_unsubscribe_response () =
  let resource_unsubscribe _ctx _uri = () in
  let resource_subscribe _ctx _uri = () in
  let resource_read _ctx uri = Ok [Resource_contents.text ~uri "data"] in
  let p = make_dispatch ~resource_subscribe ~resource_unsubscribe ~resource_read () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/subscribe","params":{"uri":"file:///x"}}|} in
  let r = send p {|{"jsonrpc":"2.0","id":11,"method":"resources/unsubscribe","params":{"uri":"file:///x"}}|} in
  Alcotest.(check bool) "not error" false (is_error_response r)

let tests = [
  ("happy path", [
    Alcotest.test_case "ping" `Quick test_ping;
    Alcotest.test_case "tools/list" `Quick test_tools_list;
    Alcotest.test_case "tools/call" `Quick test_tools_call;
    Alcotest.test_case "resources/list" `Quick test_resources_list;
    Alcotest.test_case "resources/read" `Quick test_resources_read;
    Alcotest.test_case "resources/templates/list" `Quick test_resources_templates_list;
    Alcotest.test_case "prompts/list" `Quick test_prompts_list;
    Alcotest.test_case "prompts/get" `Quick test_prompts_get;
    Alcotest.test_case "completion" `Quick test_completion;
    Alcotest.test_case "logging/setLevel" `Quick test_logging_set_level;
    Alcotest.test_case "capabilities" `Quick test_init_capabilities;
    Alcotest.test_case "progress notification" `Quick test_progress_notification;
    Alcotest.test_case "log notification" `Quick test_log_notification;
    Alcotest.test_case "batch" `Quick test_batch;
    Alcotest.test_case "version" `Quick test_init_version;
    Alcotest.test_case "subscribe response" `Quick test_subscribe_response;
    Alcotest.test_case "unsubscribe response" `Quick test_unsubscribe_response;
  ]);
]
