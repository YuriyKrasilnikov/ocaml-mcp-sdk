open Mcp_protocol
open Helpers

let test_ping_before_init () =
  let p = make_dispatch () in
  let _ = send p {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|} in
  let r = send p {|{"jsonrpc":"2.0","id":2,"method":"ping"}|} in
  Alcotest.(check bool) "ping ok before initialized" false (is_error_response r)

let test_logging_before_init () =
  let logging_set_level _ctx _level = () in
  let p = make_dispatch ~logging_set_level () in
  let _ = send p {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|} in
  let r = send p {|{"jsonrpc":"2.0","id":2,"method":"logging/setLevel","params":{"level":"info"}}|} in
  Alcotest.(check bool) "logging ok before initialized" false (is_error_response r)

let test_tools_call_before_init () =
  let p = make_dispatch () in
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"hi"}}}|} in
  Alcotest.(check bool) "rejected" true (is_error_response r)

let test_tools_call_after_init () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"hi"}}}|} in
  Alcotest.(check bool) "ok" false (is_error_response r)

let test_double_init () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":2,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|} in
  Alcotest.(check bool) "rejected" true (is_error_response r)

let test_double_initialized () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","method":"notifications/initialized"}|} in
  Alcotest.(check bool) "ignored" true (r = None)

let test_resources_read_before_init () =
  let resource_read _ctx uri = Ok [Resource_contents.text ~uri "data"] in
  let p = make_dispatch ~resource_read () in
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/read","params":{"uri":"file:///x"}}|} in
  Alcotest.(check bool) "rejected" true (is_error_response r)

let test_prompts_get_before_init () =
  let prompt_get _ctx _name _args = Ok { Prompt_get_result.description = None; messages = []; meta = None } in
  let prompt_list _ctx _cursor = ([{ Prompt.name = "p"; description = None; arguments = None }], None) in
  let p = make_dispatch ~prompt_list ~prompt_get () in
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"prompts/get","params":{"name":"p"}}|} in
  Alcotest.(check bool) "rejected" true (is_error_response r)

let test_completion_before_init () =
  let completion _ctx _ref _arg = { Completion_result.values = []; total = None; has_more = None } in
  let p = make_dispatch ~completion () in
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"completion/complete","params":{"ref":{"type":"ref/prompt","name":"x"},"argument":{"name":"a","value":"b"}}}|} in
  Alcotest.(check bool) "rejected" true (is_error_response r)

let test_subscribe_before_init () =
  let resource_subscribe _ctx _uri = () in
  let resource_read _ctx uri = Ok [Resource_contents.text ~uri "data"] in
  let p = make_dispatch ~resource_subscribe ~resource_read () in
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/subscribe","params":{"uri":"file:///x"}}|} in
  Alcotest.(check bool) "rejected" true (is_error_response r)

let tests = [
  ("state-dependent", [
    Alcotest.test_case "ping before init" `Quick test_ping_before_init;
    Alcotest.test_case "logging before init" `Quick test_logging_before_init;
    Alcotest.test_case "tools/call before init" `Quick test_tools_call_before_init;
    Alcotest.test_case "tools/call after init" `Quick test_tools_call_after_init;
    Alcotest.test_case "double init" `Quick test_double_init;
    Alcotest.test_case "double initialized" `Quick test_double_initialized;
    Alcotest.test_case "resources/read before init" `Quick test_resources_read_before_init;
    Alcotest.test_case "prompts/get before init" `Quick test_prompts_get_before_init;
    Alcotest.test_case "completion before init" `Quick test_completion_before_init;
    Alcotest.test_case "subscribe before init" `Quick test_subscribe_before_init;
  ]);
]
