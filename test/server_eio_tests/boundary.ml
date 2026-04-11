open Mcp_protocol
open Mcp_server_eio
open Helpers

let test_no_args_no_required () =
  let handler _ctx _args = Ok [Content.text "ok"] in
  let tool = Tool_def.make ~name:"noargs" ~schema:(json {|{"type":"object"}|}) ~handler () in
  let p = make_dispatch ~tools:[tool] () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"noargs"}}|} in
  Alcotest.(check bool) "not error" false (is_error_response r)

let test_null_args_required () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":null}}|} in
  Alcotest.(check bool) "is error" true (is_error_response r)

let test_batch_single () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send_json p (json {|[{"jsonrpc":"2.0","id":10,"method":"ping"}]|}) in
  match r with
  | Some (`List [_]) -> ()
  | _ -> Alcotest.fail "expected batch of 1"

let test_batch_mixed () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send_json p (json {|[{"jsonrpc":"2.0","id":10,"method":"ping"},{"jsonrpc":"2.0","method":"notifications/initialized"}]|}) in
  match r with
  | Some (`List [_]) -> ()
  | _ -> Alcotest.fail "expected batch of 1 response"

let test_empty_uri () =
  let resource_read _ctx _uri = Ok [Resource_contents.text ~uri:"" "data"] in
  let p = make_dispatch ~resource_read () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/read","params":{"uri":""}}|} in
  Alcotest.(check bool) "is error" true (is_error_response r)

let test_handler_error_is_tool_error () =
  let p = make_dispatch ~tools:[make_error_tool ()] () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"fail"}}|} in
  match r with
  | Some (`Assoc fields) ->
    (match List.assoc_opt "result" fields with
     | Some (`Assoc r) ->
       (match List.assoc_opt "isError" r with
        | Some (`Bool true) -> ()
        | _ -> Alcotest.fail "expected isError=true")
     | _ -> Alcotest.fail "expected result not error")
  | _ -> Alcotest.fail "no response"

let test_prompt_no_args () =
  let prompt_get _ctx _name _args = Ok { Prompt_get_result.description = None; messages = []; meta = None } in
  let prompt_list _ctx _cursor =
    ([{ Prompt.name = "p"; description = None; arguments = None }], None) in
  let p = make_dispatch ~prompt_list ~prompt_get () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"prompts/get","params":{"name":"p"}}|} in
  Alcotest.(check bool) "not error" false (is_error_response r)

let test_empty_resource_contents () =
  let resource_read _ctx _uri = Ok [] in
  let p = make_dispatch ~resource_read () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/read","params":{"uri":"file:///x"}}|} in
  match get_result_field "contents" r with
  | Some (`List []) -> ()
  | _ -> Alcotest.fail "expected empty contents"

let test_no_tools_no_capability () =
  let p = make_dispatch ~tools:[] () in
  let r = send p
    {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|} in
  match get_result_field "capabilities" r with
  | Some (`Assoc caps) ->
    Alcotest.(check bool) "no tools" false (List.mem_assoc "tools" caps)
  | _ -> Alcotest.fail "expected capabilities"

let test_batch_all_notifications () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send_json p (json {|[{"jsonrpc":"2.0","method":"notifications/roots/list_changed"},{"jsonrpc":"2.0","method":"notifications/roots/list_changed"}]|}) in
  Alcotest.(check bool) "no response for all-notification batch" true (r = None)

let test_progress_zero () =
  let handler (ctx : Context.t) _args =
    Context.report_progress ctx ~progress:0.0 ();
    Context.report_progress ctx ~progress:0.5 ();
    Ok [Content.text "done"] in
  let tool = Tool_def.make ~name:"prog0" ~schema:(json {|{"type":"object"}|}) ~handler () in
  let p = make_dispatch ~tools:[tool] () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"prog0","_meta":{"progressToken":1}}}|} in
  Alcotest.(check bool) "at least 1 progress" true (count_notifications "notifications/progress" >= 1)

let test_empty_tool_name () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":""}}|} in
  Alcotest.(check bool) "error for empty name" true (is_error_response r)

let test_tool_args_extra_fields () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"hello","bonus":42}}}|} in
  Alcotest.(check bool) "not error" false (is_error_response r)

let test_large_batch () =
  let p = make_dispatch () in
  init_sequence p;
  let items = List.init 50 (fun i ->
    Printf.sprintf {|{"jsonrpc":"2.0","id":%d,"method":"ping"}|} (100 + i)
  ) in
  let batch_str = "[" ^ String.concat "," items ^ "]" in
  let r = send_json p (json batch_str) in
  match r with
  | Some (`List responses) ->
    Alcotest.(check int) "50 responses" 50 (List.length responses)
  | _ -> Alcotest.fail "expected batch response"

let test_prompts_get_many_args () =
  let prompt_get _ctx _name _args = Ok { Prompt_get_result.description = None; messages = []; meta = None } in
  let prompt_list _ctx _cursor =
    ([{ Prompt.name = "multi"; description = None;
        arguments = Some [
          { Prompt_argument.name = "a"; description = None; required = Some true };
          { Prompt_argument.name = "b"; description = None; required = Some true };
          { Prompt_argument.name = "c"; description = None; required = Some false };
        ] }], None) in
  let p = make_dispatch ~prompt_list ~prompt_get () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"prompts/get","params":{"name":"multi","arguments":{"a":"1","b":"2","c":"3"}}}|} in
  Alcotest.(check bool) "not error" false (is_error_response r)

let test_completion_empty_value () =
  let completion _ctx _ref _arg = { Completion_result.values = []; total = Some 0; has_more = Some false } in
  let p = make_dispatch ~completion () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"completion/complete","params":{"ref":{"type":"ref/prompt","name":"x"},"argument":{"name":"a","value":""}}}|} in
  Alcotest.(check bool) "not error" false (is_error_response r)

let test_logging_all_levels () =
  let levels_set = ref [] in
  let logging_set_level _ctx level = levels_set := level :: !levels_set in
  let p = make_dispatch ~logging_set_level () in
  init_sequence p;
  let all_levels = ["debug";"info";"notice";"warning";"error";"critical";"alert";"emergency"] in
  List.iteri (fun i lvl ->
    let msg = Printf.sprintf {|{"jsonrpc":"2.0","id":%d,"method":"logging/setLevel","params":{"level":"%s"}}|} (10+i) lvl in
    let r = send p msg in
    Alcotest.(check bool) (Printf.sprintf "%s ok" lvl) false (is_error_response r)
  ) all_levels;
  Alcotest.(check int) "all 8 levels set" 8 (List.length !levels_set)

let tests = [
  ("boundary", [
    Alcotest.test_case "no args no required" `Quick test_no_args_no_required;
    Alcotest.test_case "null args required" `Quick test_null_args_required;
    Alcotest.test_case "batch single" `Quick test_batch_single;
    Alcotest.test_case "batch mixed" `Quick test_batch_mixed;
    Alcotest.test_case "empty uri" `Quick test_empty_uri;
    Alcotest.test_case "handler error is tool error" `Quick test_handler_error_is_tool_error;
    Alcotest.test_case "prompt no args" `Quick test_prompt_no_args;
    Alcotest.test_case "empty contents" `Quick test_empty_resource_contents;
    Alcotest.test_case "no tools no cap" `Quick test_no_tools_no_capability;
    Alcotest.test_case "batch all notifications" `Quick test_batch_all_notifications;
    Alcotest.test_case "progress zero" `Quick test_progress_zero;
    Alcotest.test_case "empty tool name" `Quick test_empty_tool_name;
    Alcotest.test_case "tool args extra fields" `Quick test_tool_args_extra_fields;
    Alcotest.test_case "large batch" `Quick test_large_batch;
    Alcotest.test_case "prompts/get many args" `Quick test_prompts_get_many_args;
    Alcotest.test_case "completion empty value" `Quick test_completion_empty_value;
    Alcotest.test_case "logging all levels" `Quick test_logging_all_levels;
  ]);
]
