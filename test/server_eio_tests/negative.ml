open Mcp_protocol
open Mcp_server_eio
open Helpers

let test_invalid_tool_args () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":123}}}|} in
  Alcotest.(check bool) "is error" true (is_error_response r);
  Alcotest.(check (option int)) "code" (Some (-32602)) (get_error_code r)

let test_unknown_tool () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"nonexistent"}}|} in
  Alcotest.(check bool) "is error" true (is_error_response r)

let test_path_traversal () =
  let resource_read _ctx _uri = Ok [Resource_contents.text ~uri:"x" "data"] in
  let p = make_dispatch ~resource_read () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/read","params":{"uri":"file:///../../etc/passwd"}}|} in
  Alcotest.(check bool) "is error" true (is_error_response r)

let test_missing_prompt_arg () =
  let prompt_get _ctx _name _args = Ok { Prompt_get_result.description = None; messages = []; meta = None } in
  let prompt_list _ctx _cursor =
    ([{ Prompt.name = "p"; description = None;
        arguments = Some [{ Prompt_argument.name = "required_arg"; description = None; required = Some true }] }], None) in
  let p = make_dispatch ~prompt_list ~prompt_get () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"prompts/get","params":{"name":"p"}}|} in
  Alcotest.(check bool) "is error" true (is_error_response r)

let test_invalid_completion_ref () =
  let completion _ctx _ref _arg = { Completion_result.values = []; total = None; has_more = None } in
  let p = make_dispatch ~completion () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"completion/complete","params":{"ref":{"type":"ref/unknown"},"argument":{"name":"x","value":"y"}}}|} in
  Alcotest.(check bool) "is error" true (is_error_response r)

let test_before_init () =
  let p = make_dispatch () in
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"hi"}}}|} in
  Alcotest.(check bool) "is error" true (is_error_response r)

let test_unsupported_version () =
  let p = make_dispatch () in
  let r = send p
    {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"1999-01-01","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|} in
  match get_result_field "protocolVersion" r with
  | Some (`String v) -> Alcotest.(check bool) "not requested" true (v <> "1999-01-01")
  | _ -> Alcotest.fail "expected version response"

let test_hook_before_tool () =
  let hooks = { Server.default_hooks with
    before_tool_call = (fun _ctx _name _args -> Error (Error.invalid_params "denied")) } in
  let p = make_dispatch ~hooks () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"hi"}}}|} in
  Alcotest.(check bool) "is error" true (is_error_response r)

let test_hook_before_resource () =
  let hooks = { Server.default_hooks with
    before_resource_read = (fun _ctx _uri -> Error (Error.invalid_params "denied")) } in
  let resource_read _ctx _uri = Ok [Resource_contents.text ~uri:"x" "data"] in
  let p = make_dispatch ~hooks ~resource_read () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/read","params":{"uri":"file:///x"}}|} in
  Alcotest.(check bool) "is error" true (is_error_response r)

let test_log_filtered () =
  let hooks = { Server.default_hooks with
    filter_log = (fun _l -> None) } in
  let handler (ctx : Context.t) _args =
    Context.log ctx ~level:Logging_level.Info ~data:(`String "secret") ();
    Ok [Content.text "ok"] in
  let tool = Tool_def.make ~name:"logger" ~schema:(json {|{"type":"object"}|}) ~handler () in
  let p = make_dispatch ~hooks ~tools:[tool] () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"logger"}}|} in
  Alcotest.(check int) "no logs" 0 (count_notifications "notifications/message")

let test_unknown_method () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"custom/unknown"}|} in
  Alcotest.(check bool) "is error" true (is_error_response r);
  Alcotest.(check (option int)) "code" (Some (-32601)) (get_error_code r)

let test_duplicate_id () =
  let p = make_dispatch () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"ping"}|} in
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"ping"}|} in
  Alcotest.(check bool) "duplicate id rejected" true (is_error_response r)

let test_handler_exception () =
  let handler (_ctx : Context.t) _args = failwith "unexpected crash" in
  let tool = Tool_def.make ~name:"crasher" ~schema:(json {|{"type":"object"}|}) ~handler () in
  let p = make_dispatch ~tools:[tool] () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"crasher"}}|} in
  match r with
  | Some (`Assoc fields) ->
    (match List.assoc_opt "result" fields with
     | Some (`Assoc r) ->
       (match List.assoc_opt "isError" r with
        | Some (`Bool true) -> ()
        | _ -> Alcotest.fail "expected isError=true for exception")
     | _ -> Alcotest.fail "expected result not jsonrpc error")
  | _ -> Alcotest.fail "no response"

let test_resource_read_error () =
  let resource_read _ctx _uri = Error "not found" in
  let p = make_dispatch ~resource_read () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/read","params":{"uri":"file:///missing"}}|} in
  Alcotest.(check bool) "is error" true (is_error_response r)

let test_unknown_prompt () =
  let prompt_get _ctx name _args =
    if name = "known" then Ok { Prompt_get_result.description = None; messages = []; meta = None }
    else Error "unknown prompt" in
  let prompt_list _ctx _cursor =
    ([{ Prompt.name = "known"; description = None; arguments = None }], None) in
  let p = make_dispatch ~prompt_list ~prompt_get () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"prompts/get","params":{"name":"unknown_prompt"}}|} in
  Alcotest.(check bool) "is error" true (is_error_response r)

let test_resources_list_not_configured () =
  let p = make_dispatch ~tools:[] () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/list"}|} in
  Alcotest.(check bool) "error" true (is_error_response r);
  Alcotest.(check (option int)) "code" (Some (-32601)) (get_error_code r)

let test_resource_templates_not_configured () =
  let p = make_dispatch ~tools:[] () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/templates/list"}|} in
  Alcotest.(check bool) "error" true (is_error_response r);
  Alcotest.(check (option int)) "code" (Some (-32601)) (get_error_code r)

let test_prompts_list_not_configured () =
  let p = make_dispatch ~tools:[] () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"prompts/list"}|} in
  Alcotest.(check bool) "error" true (is_error_response r);
  Alcotest.(check (option int)) "code" (Some (-32601)) (get_error_code r)

let test_completion_not_configured () =
  let p = make_dispatch ~tools:[] () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"completion/complete","params":{"ref":{"type":"ref/prompt","name":"x"},"argument":{"name":"a","value":"b"}}}|} in
  Alcotest.(check bool) "error" true (is_error_response r);
  Alcotest.(check (option int)) "code" (Some (-32601)) (get_error_code r)

let test_invalid_log_level () =
  let logging_set_level _ctx _level = () in
  let p = make_dispatch ~logging_set_level () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"logging/setLevel","params":{"level":"INVALID_LEVEL"}}|} in
  Alcotest.(check bool) "error" true (is_error_response r)

let test_subscribe_not_configured () =
  let p = make_dispatch ~tools:[] () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/subscribe","params":{"uri":"file:///x"}}|} in
  Alcotest.(check bool) "error" true (is_error_response r)

let test_invalid_jsonrpc_structure () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0"}|} in
  Alcotest.(check bool) "error" true (is_error_response r || r = None)

let test_batch_with_invalid () =
  let p = make_dispatch () in
  init_sequence p;
  let batch = json {|[{"jsonrpc":"2.0","id":10,"method":"ping"},{"jsonrpc":"2.0","id":11,"method":"custom/nonexistent"}]|} in
  let r = send_json p batch in
  match r with
  | Some (`List responses) ->
    Alcotest.(check int) "2 responses" 2 (List.length responses);
    let has_error = List.exists (fun j ->
      match j with `Assoc f -> List.mem_assoc "error" f | _ -> false
    ) responses in
    Alcotest.(check bool) "has error" true has_error
  | _ -> Alcotest.fail "expected batch"

let tests = [
  ("negative", [
    Alcotest.test_case "invalid tool args" `Quick test_invalid_tool_args;
    Alcotest.test_case "unknown tool" `Quick test_unknown_tool;
    Alcotest.test_case "path traversal" `Quick test_path_traversal;
    Alcotest.test_case "missing prompt arg" `Quick test_missing_prompt_arg;
    Alcotest.test_case "invalid completion ref" `Quick test_invalid_completion_ref;
    Alcotest.test_case "before init" `Quick test_before_init;
    Alcotest.test_case "unsupported version" `Quick test_unsupported_version;
    Alcotest.test_case "hook before tool" `Quick test_hook_before_tool;
    Alcotest.test_case "hook before resource" `Quick test_hook_before_resource;
    Alcotest.test_case "log filtered" `Quick test_log_filtered;
    Alcotest.test_case "unknown method" `Quick test_unknown_method;
    Alcotest.test_case "duplicate id" `Quick test_duplicate_id;
    Alcotest.test_case "handler exception" `Quick test_handler_exception;
    Alcotest.test_case "resource read error" `Quick test_resource_read_error;
    Alcotest.test_case "unknown prompt" `Quick test_unknown_prompt;
    Alcotest.test_case "resources/list not configured" `Quick test_resources_list_not_configured;
    Alcotest.test_case "templates not configured" `Quick test_resource_templates_not_configured;
    Alcotest.test_case "prompts/list not configured" `Quick test_prompts_list_not_configured;
    Alcotest.test_case "completion not configured" `Quick test_completion_not_configured;
    Alcotest.test_case "invalid log level" `Quick test_invalid_log_level;
    Alcotest.test_case "subscribe not configured" `Quick test_subscribe_not_configured;
    Alcotest.test_case "invalid jsonrpc structure" `Quick test_invalid_jsonrpc_structure;
    Alcotest.test_case "batch with invalid" `Quick test_batch_with_invalid;
  ]);
]
