open Mcp_protocol
open Mcp_server_eio
open Helpers

let test_ping_twice () =
  let p = make_dispatch () in
  init_sequence p;
  let r1 = send p {|{"jsonrpc":"2.0","id":10,"method":"ping"}|} in
  let r2 = send p {|{"jsonrpc":"2.0","id":11,"method":"ping"}|} in
  let is_empty_result = function
    | Some (`Assoc fields) ->
      (match List.assoc_opt "result" fields with Some (`Assoc []) -> true | _ -> false)
    | _ -> false in
  Alcotest.(check bool) "r1" true (is_empty_result r1);
  Alcotest.(check bool) "r2" true (is_empty_result r2)

let test_tools_list_twice () =
  let p = make_dispatch () in
  init_sequence p;
  let r1 = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/list"}|} in
  let r2 = send p {|{"jsonrpc":"2.0","id":11,"method":"tools/list"}|} in
  let get_tools r = match get_result_field "tools" r with Some (`List t) -> Some t | _ -> None in
  Alcotest.(check bool) "same" true (get_tools r1 = get_tools r2)

let test_tool_call_twice () =
  let p = make_dispatch () in
  init_sequence p;
  let r1 = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"hello"}}}|} in
  let r2 = send p {|{"jsonrpc":"2.0","id":11,"method":"tools/call","params":{"name":"echo","arguments":{"text":"hello"}}}|} in
  let get_text r =
    match get_result_field "content" r with
    | Some (`List [(`Assoc fields)]) ->
      (match List.assoc_opt "text" fields with Some (`String s) -> Some s | _ -> None)
    | _ -> None in
  Alcotest.(check (option string)) "same" (get_text r1) (get_text r2)

let test_resources_list_twice () =
  let resource_list _ctx _cursor =
    ([{ Resource.uri = "file:///x"; name = "x"; description = None;
        mime_type = None; annotations = None; size = None }], None) in
  let p = make_dispatch ~resource_list () in
  init_sequence p;
  let r1 = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/list"}|} in
  let r2 = send p {|{"jsonrpc":"2.0","id":11,"method":"resources/list"}|} in
  let get r = match get_result_field "resources" r with Some (`List l) -> Some l | _ -> None in
  Alcotest.(check bool) "same" true (get r1 = get r2)

let test_resources_templates_twice () =
  let resource_templates _ctx _cursor =
    ([{ Resource_template.uri_template = "file:///{p}"; name = "f"; description = None; mime_type = None; annotations = None }], None) in
  let p = make_dispatch ~resource_templates () in
  init_sequence p;
  let r1 = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/templates/list"}|} in
  let r2 = send p {|{"jsonrpc":"2.0","id":11,"method":"resources/templates/list"}|} in
  let get t = match get_result_field "resourceTemplates" t with Some (`List l) -> Some l | _ -> None in
  Alcotest.(check bool) "same" true (get r1 = get r2)

let test_prompts_list_twice () =
  let prompt_list _ctx _cursor =
    ([{ Prompt.name = "p"; description = None; arguments = None }], None) in
  let p = make_dispatch ~prompt_list () in
  init_sequence p;
  let r1 = send p {|{"jsonrpc":"2.0","id":10,"method":"prompts/list"}|} in
  let r2 = send p {|{"jsonrpc":"2.0","id":11,"method":"prompts/list"}|} in
  let get t = match get_result_field "prompts" t with Some (`List l) -> Some l | _ -> None in
  Alcotest.(check bool) "same" true (get r1 = get r2)

let test_prompts_get_twice () =
  let prompt_get _ctx _name _args = Ok { Prompt_get_result.description = None; messages = []; meta = None } in
  let prompt_list _ctx _cursor = ([{ Prompt.name = "p"; description = None; arguments = None }], None) in
  let p = make_dispatch ~prompt_list ~prompt_get () in
  init_sequence p;
  let r1 = send p {|{"jsonrpc":"2.0","id":10,"method":"prompts/get","params":{"name":"p"}}|} in
  let r2 = send p {|{"jsonrpc":"2.0","id":11,"method":"prompts/get","params":{"name":"p"}}|} in
  let get t = match get_result_field "messages" t with Some j -> Some j | _ -> None in
  Alcotest.(check bool) "same" true (get r1 = get r2)

let test_completion_twice () =
  let completion _ctx _ref _arg = { Completion_result.values = ["x"]; total = None; has_more = None } in
  let p = make_dispatch ~completion () in
  init_sequence p;
  let r1 = send p {|{"jsonrpc":"2.0","id":10,"method":"completion/complete","params":{"ref":{"type":"ref/prompt","name":"x"},"argument":{"name":"a","value":"b"}}}|} in
  let r2 = send p {|{"jsonrpc":"2.0","id":11,"method":"completion/complete","params":{"ref":{"type":"ref/prompt","name":"x"},"argument":{"name":"a","value":"b"}}}|} in
  let get t = match get_result_field "completion" t with Some j -> Some j | _ -> None in
  Alcotest.(check bool) "same" true (get r1 = get r2)

let test_resources_read_twice () =
  let resource_read _ctx uri = Ok [Resource_contents.text ~uri "data"] in
  let p = make_dispatch ~resource_read () in
  init_sequence p;
  let r1 = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/read","params":{"uri":"file:///x"}}|} in
  let r2 = send p {|{"jsonrpc":"2.0","id":11,"method":"resources/read","params":{"uri":"file:///x"}}|} in
  let get t = match get_result_field "contents" t with Some j -> Some j | _ -> None in
  Alcotest.(check bool) "same" true (get r1 = get r2)

let test_logging_set_level_twice () =
  let logging_set_level _ctx _level = () in
  let p = make_dispatch ~logging_set_level () in
  init_sequence p;
  let r1 = send p {|{"jsonrpc":"2.0","id":10,"method":"logging/setLevel","params":{"level":"info"}}|} in
  let r2 = send p {|{"jsonrpc":"2.0","id":11,"method":"logging/setLevel","params":{"level":"info"}}|} in
  Alcotest.(check bool) "r1 ok" false (is_error_response r1);
  Alcotest.(check bool) "r2 ok" false (is_error_response r2)

let test_subscribe_twice () =
  let subscribed = Subscriptions.create () in
  let resource_subscribe _ctx uri = Subscriptions.subscribe subscribed uri in
  let resource_read _ctx uri = Ok [Resource_contents.text ~uri "data"] in
  let p = make_dispatch ~resource_subscribe ~resource_read () in
  init_sequence p;
  let r1 = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/subscribe","params":{"uri":"file:///x"}}|} in
  let r2 = send p {|{"jsonrpc":"2.0","id":11,"method":"resources/subscribe","params":{"uri":"file:///x"}}|} in
  Alcotest.(check bool) "r1 ok" false (is_error_response r1);
  Alcotest.(check bool) "r2 ok" false (is_error_response r2);
  Alcotest.(check bool) "still subscribed" true (Subscriptions.is_subscribed subscribed "file:///x")

let test_batch_twice () =
  let p = make_dispatch () in
  init_sequence p;
  let r1 = send_json p (json {|[{"jsonrpc":"2.0","id":10,"method":"ping"}]|}) in
  let r2 = send_json p (json {|[{"jsonrpc":"2.0","id":11,"method":"ping"}]|}) in
  let get_result = function
    | Some (`List [(`Assoc f)]) -> List.assoc_opt "result" f
    | _ -> None in
  Alcotest.(check bool) "same result" true (get_result r1 = get_result r2)

let test_non_pure_handler () =
  let counter = ref 0 in
  let handler _ctx _args =
    incr counter;
    Ok [Content.text (string_of_int !counter)] in
  let tool = Tool_def.make ~name:"counter" ~schema:(json {|{"type":"object"}|}) ~handler () in
  let p = make_dispatch ~tools:[tool] () in
  init_sequence p;
  let r1 = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"counter"}}|} in
  let r2 = send p {|{"jsonrpc":"2.0","id":11,"method":"tools/call","params":{"name":"counter"}}|} in
  let get_text r = match get_result_field "content" r with
    | Some (`List [(`Assoc f)]) -> (match List.assoc_opt "text" f with Some (`String s) -> Some s | _ -> None)
    | _ -> None in
  Alcotest.(check bool) "r1 ok" false (is_error_response r1);
  Alcotest.(check bool) "r2 ok" false (is_error_response r2);
  Alcotest.(check bool) "different results" true (get_text r1 <> get_text r2)

let tests = [
  ("idempotency", [
    Alcotest.test_case "ping twice" `Quick test_ping_twice;
    Alcotest.test_case "tools/list twice" `Quick test_tools_list_twice;
    Alcotest.test_case "tool call twice" `Quick test_tool_call_twice;
    Alcotest.test_case "resources/list twice" `Quick test_resources_list_twice;
    Alcotest.test_case "resources/templates twice" `Quick test_resources_templates_twice;
    Alcotest.test_case "prompts/list twice" `Quick test_prompts_list_twice;
    Alcotest.test_case "prompts/get twice" `Quick test_prompts_get_twice;
    Alcotest.test_case "completion twice" `Quick test_completion_twice;
    Alcotest.test_case "resources/read twice" `Quick test_resources_read_twice;
    Alcotest.test_case "logging/setLevel twice" `Quick test_logging_set_level_twice;
    Alcotest.test_case "subscribe twice" `Quick test_subscribe_twice;
    Alcotest.test_case "batch twice" `Quick test_batch_twice;
    Alcotest.test_case "non-pure handler" `Quick test_non_pure_handler;
  ]);
]
