open Mcp_protocol
open Mcp_server_eio
open Helpers

(* Helper: create dispatch_ctx with shared server but separate session *)
let make_two_sessions ?tools () =
  let server = make_server ?tools () in
  let a = { server; session = Session.create () } in
  let b = { server; session = Session.create () } in
  (a, b)

(* 1. Happy: two sessions, init both, tools/call both → Ok *)
let test_two_sessions_both_ok () =
  let (a, b) = make_two_sessions () in
  init_sequence a;
  init_sequence b;
  let ra = send a {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"A"}}}|} in
  let rb = send b {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"B"}}}|} in
  Alcotest.(check bool) "a ok" false (is_error_response ra);
  Alcotest.(check bool) "b ok" false (is_error_response rb)

(* 2. State: init one, tools/call in other → Error *)
let test_uninit_session_rejected () =
  let (a, b) = make_two_sessions () in
  init_sequence a;
  (* b not initialized *)
  let rb = send b {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"B"}}}|} in
  Alcotest.(check bool) "b rejected" true (is_error_response rb);
  let ra = send a {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"A"}}}|} in
  Alcotest.(check bool) "a ok" false (is_error_response ra)

(* 3. Boundary: same request id in both sessions → both Ok *)
let test_same_id_different_sessions () =
  let (a, b) = make_two_sessions () in
  init_sequence a;
  init_sequence b;
  let ra = send a {|{"jsonrpc":"2.0","id":42,"method":"ping"}|} in
  let rb = send b {|{"jsonrpc":"2.0","id":42,"method":"ping"}|} in
  Alcotest.(check bool) "a ok" false (is_error_response ra);
  Alcotest.(check bool) "b ok" false (is_error_response rb)

(* 4. Invariant: duplicate id in one session, same id ok in other *)
let test_duplicate_id_per_session () =
  let (a, b) = make_two_sessions () in
  init_sequence a;
  init_sequence b;
  let _ = send a {|{"jsonrpc":"2.0","id":10,"method":"ping"}|} in
  let ra_dup = send a {|{"jsonrpc":"2.0","id":10,"method":"ping"}|} in
  let rb = send b {|{"jsonrpc":"2.0","id":10,"method":"ping"}|} in
  Alcotest.(check bool) "a duplicate rejected" true (is_error_response ra_dup);
  Alcotest.(check bool) "b ok" false (is_error_response rb)

(* 5. Equivalence: same server config → same capabilities *)
let test_same_capabilities () =
  let (a, b) = make_two_sessions () in
  let ra = send a {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|} in
  let rb = send b {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|} in
  let caps_a = get_result_field "capabilities" ra in
  let caps_b = get_result_field "capabilities" rb in
  Alcotest.(check bool) "same caps" true (caps_a = caps_b)

(* 6. Combinatorial: terminate one → other continues *)
let test_terminate_one_other_continues () =
  let (a, b) = make_two_sessions () in
  init_sequence a;
  init_sequence b;
  (* "terminate" a by closing lifecycle *)
  a.session.lifecycle.state <- Closed;
  let ra = send a {|{"jsonrpc":"2.0","id":10,"method":"ping"}|} in
  let rb = send b {|{"jsonrpc":"2.0","id":10,"method":"ping"}|} in
  Alcotest.(check bool) "a rejected" true (is_error_response ra);
  Alcotest.(check bool) "b ok" false (is_error_response rb)

(* 7. State: rate limit in one → other not limited *)
let test_rate_limit_per_session () =
  let (a, b) = make_two_sessions () in
  init_sequence a;
  init_sequence b;
  (* exhaust rate limit on a *)
  for i = 1 to 60 do
    let _ = send a (Printf.sprintf {|{"jsonrpc":"2.0","id":%d,"method":"tools/call","params":{"name":"echo","arguments":{"text":"x"}}}|} (100+i)) in ()
  done;
  (* b should still work *)
  let rb = send b {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"ok"}}}|} in
  Alcotest.(check bool) "b not rate limited" false (is_error_response rb)

(* 8. State: cancel in one → other handler unaffected *)
let test_cancel_per_session () =
  let (a, b) = make_two_sessions () in
  init_sequence a;
  init_sequence b;
  let _ = send a {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"a"}}}|} in
  let _ = send a {|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":10}}|} in
  let rb = send b {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"b"}}}|} in
  Alcotest.(check bool) "b ok" false (is_error_response rb)

(* 9. Combinatorial: init A → tools/call → init B → tools/call → both Ok *)
let test_sequential_session_creation () =
  let (a, b) = make_two_sessions () in
  init_sequence a;
  let ra = send a {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"a"}}}|} in
  init_sequence b;
  let rb = send b {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"b"}}}|} in
  Alcotest.(check bool) "a ok" false (is_error_response ra);
  Alcotest.(check bool) "b ok" false (is_error_response rb)

(* 10. Boundary: 10 sessions all init and tools/call *)
let test_many_sessions () =
  let server = make_server () in
  let sessions = List.init 10 (fun _ -> { server; session = Session.create () }) in
  List.iter init_sequence sessions;
  let results = List.mapi (fun i ctx ->
    send ctx (Printf.sprintf {|{"jsonrpc":"2.0","id":%d,"method":"ping"}|} (10+i))
  ) sessions in
  List.iter (fun r ->
    Alcotest.(check bool) "ok" false (is_error_response r)
  ) results

(* 11. Equivalence: different server configs → different tools *)
let test_different_server_configs () =
  let tool_a = Tool_def.make ~name:"tool_a" ~schema:(json {|{"type":"object"}|})
    ~handler:(fun _ctx _args -> Ok [Content.text "A"]) () in
  let tool_b = Tool_def.make ~name:"tool_b" ~schema:(json {|{"type":"object"}|})
    ~handler:(fun _ctx _args -> Ok [Content.text "B"]) () in
  let a = { server = make_server ~tools:[tool_a] (); session = Session.create () } in
  let b = { server = make_server ~tools:[tool_b] (); session = Session.create () } in
  init_sequence a;
  init_sequence b;
  let ra = send a {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"tool_a"}}|} in
  let rb = send b {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"tool_b"}}|} in
  Alcotest.(check bool) "a ok" false (is_error_response ra);
  Alcotest.(check bool) "b ok" false (is_error_response rb);
  let ra_wrong = send a {|{"jsonrpc":"2.0","id":11,"method":"tools/call","params":{"name":"tool_b"}}|} in
  Alcotest.(check bool) "a rejects tool_b" true (is_error_response ra_wrong)

(* 12. Combinatorial: A init, B init, A double init → Error, B tools/call → Ok *)
let test_double_init_isolation () =
  let (a, b) = make_two_sessions () in
  init_sequence a;
  init_sequence b;
  let ra = send a {|{"jsonrpc":"2.0","id":99,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|} in
  let rb = send b {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"ok"}}}|} in
  Alcotest.(check bool) "a double init rejected" true (is_error_response ra);
  Alcotest.(check bool) "b ok" false (is_error_response rb)

(* 13. Invariant: notification in one session not received by other *)
let test_notification_isolation () =
  let (a, b) = make_two_sessions () in
  init_sequence a;
  init_sequence b;
  let handler (ctx : Context.t) _args =
    Context.log ctx ~level:Logging_level.Info ~data:(`String "from_a") ();
    Ok [Content.text "ok"] in
  let tool = Tool_def.make ~name:"logger" ~schema:(json {|{"type":"object"}|}) ~handler () in
  let server = make_server ~tools:[tool] () in
  let a = { server; session = Session.create () } in
  let b = { server; session = Session.create () } in
  init_sequence a;
  init_sequence b;
  (* Send tool call to a, collect notifications *)
  let _ = send a {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"logger"}}|} in
  let a_logs = count_notifications "notifications/message" in
  (* Now send to b — reset notifications first *)
  let _ = send b {|{"jsonrpc":"2.0","id":10,"method":"ping"}|} in
  let b_logs = count_notifications "notifications/message" in
  Alcotest.(check bool) "a got logs" true (a_logs >= 1);
  Alcotest.(check int) "b got no logs from a" 0 b_logs

(* 14. Idempotency: session A call, session B call, create C, init C, A still works *)
let test_session_creation_doesnt_affect_existing () =
  let server = make_server () in
  let a = { server; session = Session.create () } in
  init_sequence a;
  let _ = send a {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"first"}}}|} in
  let c = { server; session = Session.create () } in
  init_sequence c;
  let ra = send a {|{"jsonrpc":"2.0","id":11,"method":"tools/call","params":{"name":"echo","arguments":{"text":"still works"}}}|} in
  Alcotest.(check bool) "a still ok" false (is_error_response ra)

(* 15. Negative: cancel nonexistent id in other session → no-op *)
let test_cancel_wrong_session () =
  let (a, b) = make_two_sessions () in
  init_sequence a;
  init_sequence b;
  let _ = send a {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"a"}}}|} in
  (* Cancel id 10 in session b — should be no-op, not crash *)
  let r = send b {|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":10}}|} in
  Alcotest.(check bool) "no response" true (r = None)

(* 16. Combinatorial: terminate → create new → init → tools/call → Ok *)
let test_terminate_then_new_session () =
  let server = make_server () in
  let a = { server; session = Session.create () } in
  init_sequence a;
  a.session.lifecycle.state <- Closed;
  let ra = send a {|{"jsonrpc":"2.0","id":10,"method":"ping"}|} in
  Alcotest.(check bool) "a closed" true (is_error_response ra);
  let b = { server; session = Session.create () } in
  init_sequence b;
  let rb = send b {|{"jsonrpc":"2.0","id":10,"method":"ping"}|} in
  Alcotest.(check bool) "b ok" false (is_error_response rb)

(* 17. Invariant: rate limits count independently *)
let test_rate_limit_counts_independent () =
  let (a, b) = make_two_sessions () in
  init_sequence a;
  init_sequence b;
  let a_errors = ref 0 in
  let b_errors = ref 0 in
  for i = 1 to 55 do
    let ra = send a (Printf.sprintf {|{"jsonrpc":"2.0","id":%d,"method":"tools/call","params":{"name":"echo","arguments":{"text":"x"}}}|} (100+i)) in
    if is_error_response ra then incr a_errors
  done;
  for i = 1 to 3 do
    let rb = send b (Printf.sprintf {|{"jsonrpc":"2.0","id":%d,"method":"tools/call","params":{"name":"echo","arguments":{"text":"x"}}}|} (100+i)) in
    if is_error_response rb then incr b_errors
  done;
  Alcotest.(check bool) "a hit limit" true (!a_errors > 0);
  Alcotest.(check int) "b no errors" 0 !b_errors

(* 18. Negative: notification from one session not visible to other *)
let test_progress_isolation () =
  let (a, b) = make_two_sessions ~tools:[make_progress_tool ()] () in
  init_sequence a;
  init_sequence b;
  let _ = send a {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"progress_tool","_meta":{"progressToken":1}}}|} in
  let a_progress = count_notifications "notifications/progress" in
  let _ = send b {|{"jsonrpc":"2.0","id":10,"method":"ping"}|} in
  let b_progress = count_notifications "notifications/progress" in
  Alcotest.(check bool) "a got progress" true (a_progress >= 1);
  Alcotest.(check int) "b got no progress" 0 b_progress

(* 19. State: one Initialized, other Created → same action different result *)
let test_same_action_different_state () =
  let (a, b) = make_two_sessions () in
  init_sequence a;
  (* b stays Created *)
  let ra = send a {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"x"}}}|} in
  let rb = send b {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"x"}}}|} in
  Alcotest.(check bool) "a ok" false (is_error_response ra);
  Alcotest.(check bool) "b rejected" true (is_error_response rb)

(* 20. Idempotency: create session, don't init, create another, init → first still Created *)
let test_new_session_doesnt_init_old () =
  let server = make_server () in
  let a = { server; session = Session.create () } in
  let b = { server; session = Session.create () } in
  init_sequence b;
  let ra = send a {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"x"}}}|} in
  Alcotest.(check bool) "a still not initialized" true (is_error_response ra)

(* 21. Negative: progress from one session doesn't leak *)
let test_progress_no_leak () =
  let handler (ctx : Context.t) _args =
    Context.report_progress ctx ~progress:0.5 ();
    Ok [Content.text "done"] in
  let tool = Tool_def.make ~name:"prog" ~schema:(json {|{"type":"object"}|}) ~handler () in
  let server = make_server ~tools:[tool] () in
  let a = { server; session = Session.create () } in
  let b = { server; session = Session.create () } in
  init_sequence a;
  init_sequence b;
  let _ = send a {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"prog","_meta":{"progressToken":1}}}|} in
  let _ = send b {|{"jsonrpc":"2.0","id":10,"method":"ping"}|} in
  let b_progress = count_notifications "notifications/progress" in
  Alcotest.(check int) "b no progress" 0 b_progress

(* 22. Idempotency: two fresh sessions both Created, both accept initialize *)
let test_two_fresh_sessions () =
  let (a, b) = make_two_sessions () in
  let ra = send a {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"a","version":"1"}}}|} in
  let rb = send b {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"b","version":"1"}}}|} in
  Alcotest.(check bool) "a init ok" false (is_error_response ra);
  Alcotest.(check bool) "b init ok" false (is_error_response rb)

let tests = [
  ("multi-session", [
    Alcotest.test_case "two sessions both ok" `Quick test_two_sessions_both_ok;
    Alcotest.test_case "uninit session rejected" `Quick test_uninit_session_rejected;
    Alcotest.test_case "same id different sessions" `Quick test_same_id_different_sessions;
    Alcotest.test_case "duplicate id per session" `Quick test_duplicate_id_per_session;
    Alcotest.test_case "same capabilities" `Quick test_same_capabilities;
    Alcotest.test_case "terminate one other continues" `Quick test_terminate_one_other_continues;
    Alcotest.test_case "rate limit per session" `Quick test_rate_limit_per_session;
    Alcotest.test_case "cancel per session" `Quick test_cancel_per_session;
    Alcotest.test_case "sequential session creation" `Quick test_sequential_session_creation;
    Alcotest.test_case "many sessions" `Quick test_many_sessions;
    Alcotest.test_case "different server configs" `Quick test_different_server_configs;
    Alcotest.test_case "double init isolation" `Quick test_double_init_isolation;
    Alcotest.test_case "notification isolation" `Quick test_notification_isolation;
    Alcotest.test_case "creation doesnt affect existing" `Quick test_session_creation_doesnt_affect_existing;
    Alcotest.test_case "cancel wrong session" `Quick test_cancel_wrong_session;
    Alcotest.test_case "terminate then new session" `Quick test_terminate_then_new_session;
    Alcotest.test_case "rate limit counts independent" `Quick test_rate_limit_counts_independent;
    Alcotest.test_case "progress isolation" `Quick test_progress_isolation;
    Alcotest.test_case "same action different state" `Quick test_same_action_different_state;
    Alcotest.test_case "new session doesnt init old" `Quick test_new_session_doesnt_init_old;
    Alcotest.test_case "progress no leak" `Quick test_progress_no_leak;
    Alcotest.test_case "two fresh sessions" `Quick test_two_fresh_sessions;
  ]);
]
