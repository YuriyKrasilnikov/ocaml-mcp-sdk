open Mcp_protocol
open Mcp_server_eio
open Helpers

let test_non_monotonic_ignored () =
  let handler (ctx : Context.t) _args =
    Context.report_progress ctx ~progress:0.5 ();
    Context.report_progress ctx ~progress:0.3 ();
    Context.report_progress ctx ~progress:0.8 ();
    Ok [Content.text "done"] in
  let tool = Tool_def.make ~name:"prog" ~schema:(json {|{"type":"object"}|}) ~handler () in
  let p = make_dispatch ~tools:[tool] () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"prog","_meta":{"progressToken":1}}}|} in
  Alcotest.(check int) "2 progress" 2 (count_notifications "notifications/progress")

let test_no_token () =
  let handler (ctx : Context.t) _args =
    Context.report_progress ctx ~progress:0.5 ();
    Ok [Content.text "done"] in
  let tool = Tool_def.make ~name:"prog" ~schema:(json {|{"type":"object"}|}) ~handler () in
  let p = make_dispatch ~tools:[tool] () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"prog"}}|} in
  Alcotest.(check int) "no progress without token" 0 (count_notifications "notifications/progress")

let test_after_completion () =
  let handler (ctx : Context.t) _args =
    Context.report_progress ctx ~progress:1.0 ();
    Ok [Content.text "done"] in
  let tool = Tool_def.make ~name:"prog" ~schema:(json {|{"type":"object"}|}) ~handler () in
  let p = make_dispatch ~tools:[tool] () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"prog","_meta":{"progressToken":1}}}|} in
  Alcotest.(check bool) "progress sent during handler" true (count_notifications "notifications/progress" >= 1)

let tests = [
  ("progress", [
    Alcotest.test_case "non-monotonic ignored" `Quick test_non_monotonic_ignored;
    Alcotest.test_case "no token" `Quick test_no_token;
    Alcotest.test_case "after completion" `Quick test_after_completion;
  ]);
]
