open Mcp_protocol
open Mcp_server_eio
open Helpers

let test_call_after_cancel () =
  let p = make_dispatch () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"first"}}}|} in
  let _ = send p {|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":10,"reason":"user"}}|} in
  let r = send p {|{"jsonrpc":"2.0","id":11,"method":"tools/call","params":{"name":"echo","arguments":{"text":"second"}}}|} in
  Alcotest.(check bool) "second call ok" false (is_error_response r)

let test_subscribe_notify () =
  let subscribed = Subscriptions.create () in
  let resource_subscribe _ctx uri = Subscriptions.subscribe subscribed uri in
  let resource_unsubscribe _ctx uri = Subscriptions.unsubscribe subscribed uri in
  let resource_read _ctx uri = Ok [Resource_contents.text ~uri "data"] in
  let p = make_dispatch ~resource_subscribe ~resource_unsubscribe ~resource_read () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/subscribe","params":{"uri":"file:///x"}}|} in
  Alcotest.(check bool) "subscribed" true (Subscriptions.is_subscribed subscribed "file:///x")

let test_unsubscribe_no_notify () =
  let subscribed = Subscriptions.create () in
  let resource_subscribe _ctx uri = Subscriptions.subscribe subscribed uri in
  let resource_unsubscribe _ctx uri = Subscriptions.unsubscribe subscribed uri in
  let resource_read _ctx uri = Ok [Resource_contents.text ~uri "data"] in
  let p = make_dispatch ~resource_subscribe ~resource_unsubscribe ~resource_read () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/subscribe","params":{"uri":"file:///x"}}|} in
  let _ = send p {|{"jsonrpc":"2.0","id":11,"method":"resources/unsubscribe","params":{"uri":"file:///x"}}|} in
  Alcotest.(check bool) "unsubscribed" false (Subscriptions.is_subscribed subscribed "file:///x")

let test_progress_sequence () =
  let p = make_dispatch ~tools:[make_progress_tool ()] () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"progress_tool","_meta":{"progressToken":99}}}|} in
  Alcotest.(check bool) "3 progress" true (count_notifications "notifications/progress" = 3)

let test_interleaved_methods () =
  let logging_set_level _ctx _level = () in
  let p = make_dispatch ~logging_set_level () in
  init_sequence p;
  let r1 = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"a"}}}|} in
  let _ = send p {|{"jsonrpc":"2.0","id":11,"method":"logging/setLevel","params":{"level":"debug"}}|} in
  let r2 = send p {|{"jsonrpc":"2.0","id":12,"method":"tools/call","params":{"name":"echo","arguments":{"text":"b"}}}|} in
  Alcotest.(check bool) "r1 ok" false (is_error_response r1);
  Alcotest.(check bool) "r2 ok" false (is_error_response r2)

let test_read_doesnt_affect_list () =
  let resource_list _ctx _cursor =
    ([{ Resource.uri = "file:///x"; name = "x"; description = None;
        mime_type = None; annotations = None; size = None }], None) in
  let resource_read _ctx uri = Ok [Resource_contents.text ~uri "data"] in
  let p = make_dispatch ~resource_list ~resource_read () in
  init_sequence p;
  let list1 = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/list"}|} in
  let _ = send p {|{"jsonrpc":"2.0","id":11,"method":"resources/read","params":{"uri":"file:///x"}}|} in
  let list2 = send p {|{"jsonrpc":"2.0","id":12,"method":"resources/list"}|} in
  let get r = match get_result_field "resources" r with Some (`List l) -> Some l | _ -> None in
  Alcotest.(check bool) "list unchanged after read" true (get list1 = get list2)

let tests = [
  ("combinatorial", [
    Alcotest.test_case "call after cancel" `Quick test_call_after_cancel;
    Alcotest.test_case "subscribe" `Quick test_subscribe_notify;
    Alcotest.test_case "unsubscribe" `Quick test_unsubscribe_no_notify;
    Alcotest.test_case "progress sequence" `Quick test_progress_sequence;
    Alcotest.test_case "interleaved methods" `Quick test_interleaved_methods;
    Alcotest.test_case "read doesnt affect list" `Quick test_read_doesnt_affect_list;
  ]);
]
