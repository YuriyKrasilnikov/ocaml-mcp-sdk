open Helpers

let test_cancel_via_notification () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let _ = post ctx ~session_id:sid (ping_request ~id:10 ()) in
    let r = post ctx ~session_id:sid {|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":10}}|} in
    Alcotest.(check int) "202" 202 r.status)

let test_cancel_unknown_request () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid {|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":999}}|} in
    Alcotest.(check int) "202" 202 r.status)

let tests = [
  ("http cancel", [
    Alcotest.test_case "cancel via notification" `Quick test_cancel_via_notification;
    Alcotest.test_case "cancel unknown request" `Quick test_cancel_unknown_request;
  ]);
]
