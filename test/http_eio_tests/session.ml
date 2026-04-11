open Helpers

let test_session_id_in_init () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = post ctx init_request in
    Alcotest.(check bool) "has session id" true (get_header r "mcp-session-id" <> None))

let test_session_id_required () =
  with_server ~server:(make_server ()) (fun ctx ->
    let _ = init_session ctx in
    let r = post ctx (ping_request ()) in
    Alcotest.(check bool) "4xx without session id" true (r.status >= 400))

let test_unknown_session () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = post ctx ~session_id:"nonexistent" (ping_request ()) in
    Alcotest.(check int) "404" 404 r.status)

let test_terminated_session () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let _ = delete ctx ~session_id:sid () in
    let r = post ctx ~session_id:sid (ping_request ()) in
    Alcotest.(check int) "404" 404 r.status)

let test_delete_session () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = delete ctx ~session_id:sid () in
    Alcotest.(check int) "200" 200 r.status)

let test_delete_unknown () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = delete ctx ~session_id:"unknown" () in
    Alcotest.(check int) "404" 404 r.status)

let test_delete_without_session_id () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = delete ctx () in
    Alcotest.(check bool) "4xx" true (r.status >= 400))

let test_session_id_stable () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r1 = post ctx ~session_id:sid (ping_request ~id:10 ()) in
    let r2 = post ctx ~session_id:sid (ping_request ~id:11 ()) in
    let sid1 = get_header r1 "mcp-session-id" in
    let sid2 = get_header r2 "mcp-session-id" in
    Alcotest.(check bool) "stable" true (sid1 = sid2))

let test_session_id_ascii () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = post ctx init_request in
    match get_header r "mcp-session-id" with
    | Some sid ->
      let all_ascii = String.to_seq sid |> Seq.for_all (fun c ->
        let code = Char.code c in code >= 0x21 && code <= 0x7E) in
      Alcotest.(check bool) "visible ASCII" true all_ascii
    | None -> Alcotest.fail "no session id")

let test_double_init () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid init_request in
    Alcotest.(check bool) "error" true (r.status >= 400 || (try ignore (Str.search_forward (Str.regexp_string "error") r.body 0); true with Not_found -> false)))

let test_multiple_sessions () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid1 = init_session ctx in
    let sid2 = init_session ctx in
    Alcotest.(check bool) "different ids" true (sid1 <> sid2);
    let r1 = post ctx ~session_id:sid1 (ping_request ~id:10 ()) in
    let r2 = post ctx ~session_id:sid2 (ping_request ~id:10 ()) in
    Alcotest.(check int) "r1 200" 200 r1.status;
    Alcotest.(check int) "r2 200" 200 r2.status)

let test_session_lifecycle_isolation () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid1 = init_session ctx in
    let sid2 = init_session ctx in
    let _ = delete ctx ~session_id:sid1 () in
    let r = post ctx ~session_id:sid2 (ping_request ()) in
    Alcotest.(check int) "sid2 still works" 200 r.status)

let test_tools_before_init () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = post ctx init_request in
    let sid = match get_header r "mcp-session-id" with Some s -> s | None -> failwith "no sid" in
    let r2 = post ctx ~session_id:sid (tools_call_request "echo" {|{"text":"x"}|}) in
    Alcotest.(check bool) "rejected before initialized" true
      (r2.status >= 400 || (try ignore (Str.search_forward (Str.regexp_string "error") r2.body 0); true with Not_found -> false)))

let test_post_after_delete () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let _ = delete ctx ~session_id:sid () in
    let r = post ctx ~session_id:sid (ping_request ()) in
    Alcotest.(check int) "404" 404 r.status)

let test_get_terminated () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let _ = delete ctx ~session_id:sid () in
    let r = get ctx ~session_id:sid () in
    Alcotest.(check int) "404" 404 r.status)

let test_session_id_in_response () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid (ping_request ()) in
    Alcotest.(check bool) "has session id" true (get_header r "mcp-session-id" <> None))

let test_delete_then_delete () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r1 = delete ctx ~session_id:sid () in
    let r2 = delete ctx ~session_id:sid () in
    Alcotest.(check int) "first 200" 200 r1.status;
    Alcotest.(check int) "second 404" 404 r2.status)

let test_session_id_no_reuse () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let _ = delete ctx ~session_id:sid () in
    let sid2 = init_session ctx in
    Alcotest.(check bool) "different" true (sid <> sid2))

let test_init_then_delete_then_new () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid1 = init_session ctx in
    let _ = delete ctx ~session_id:sid1 () in
    let sid2 = init_session ctx in
    let r = post ctx ~session_id:sid2 (ping_request ()) in
    Alcotest.(check int) "200" 200 r.status)

let test_get_without_session () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = get ctx () in
    Alcotest.(check bool) "4xx" true (r.status >= 400))

let test_session_created_by_init () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid (ping_request ()) in
    Alcotest.(check int) "200" 200 r.status)

let test_expired_session () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    Eio_mock.Clock.set_time ctx.clock 7200.0;
    Eio.Fiber.yield ();
    let r = post ctx ~session_id:sid (ping_request ()) in
    Alcotest.(check int) "404 after expiry" 404 r.status)

let test_session_rate_limit_isolation () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid1 = init_session ctx in
    let sid2 = init_session ctx in
    for i = 1 to 60 do
      let _ = post ctx ~session_id:sid1 (ping_request ~id:(100+i) ()) in ()
    done;
    let r = post ctx ~session_id:sid2 (ping_request ()) in
    Alcotest.(check int) "sid2 ok" 200 r.status)

let test_cancel_isolation () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid1 = init_session ctx in
    let sid2 = init_session ctx in
    let _ = post ctx ~session_id:sid1 {|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":10}}|} in
    let r = post ctx ~session_id:sid2 (ping_request ()) in
    Alcotest.(check int) "sid2 ok" 200 r.status)

let test_different_sessions_concurrent () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid1 = init_session ctx in
    let sid2 = init_session ctx in
    let r1 = post ctx ~session_id:sid1 (ping_request ~id:10 ()) in
    let r2 = post ctx ~session_id:sid2 (ping_request ~id:10 ()) in
    Alcotest.(check int) "r1 200" 200 r1.status;
    Alcotest.(check int) "r2 200" 200 r2.status)

let test_ping_before_initialized () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = post ctx init_request in
    let sid = match get_header r "mcp-session-id" with Some s -> s | None -> failwith "no sid" in
    let r2 = post ctx ~session_id:sid (ping_request ()) in
    Alcotest.(check int) "ping ok before initialized" 200 r2.status)

let test_logging_before_initialized () =
  let logging_set_level _ctx _level = () in
  with_server ~server:(make_server ~logging_set_level ()) (fun ctx ->
    let r = post ctx init_request in
    let sid = match get_header r "mcp-session-id" with Some s -> s | None -> failwith "no sid" in
    let r2 = post ctx ~session_id:sid {|{"jsonrpc":"2.0","id":2,"method":"logging/setLevel","params":{"level":"info"}}|} in
    Alcotest.(check int) "logging ok" 200 r2.status)

let test_init_same_session_error () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid init_request in
    Alcotest.(check bool) "error" true
      (r.status >= 400 || (try ignore (Str.search_forward (Str.regexp_string "error") r.body 0); true with Not_found -> false)))

let test_notification_no_session () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = post ctx {|{"jsonrpc":"2.0","method":"notifications/roots/list_changed"}|} in
    Alcotest.(check bool) "4xx" true (r.status >= 400))

let test_get_session_a_post_session_b () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid1 = init_session ctx in
    let sid2 = init_session ctx in
    let p = get_streaming ctx ~session_id:sid1 () in
    Eio.Fiber.yield ();
    let r = post ctx ~session_id:sid2 (ping_request ()) in
    close_session_stream ctx sid1;
    let _rg = collect_get p in
    Alcotest.(check int) "200" 200 r.status)

let tests = [
  ("session", [
    Alcotest.test_case "id in init" `Quick test_session_id_in_init;
    Alcotest.test_case "id required" `Quick test_session_id_required;
    Alcotest.test_case "unknown session" `Quick test_unknown_session;
    Alcotest.test_case "terminated session" `Quick test_terminated_session;
    Alcotest.test_case "delete session" `Quick test_delete_session;
    Alcotest.test_case "delete unknown" `Quick test_delete_unknown;
    Alcotest.test_case "delete without id" `Quick test_delete_without_session_id;
    Alcotest.test_case "stable id" `Quick test_session_id_stable;
    Alcotest.test_case "ascii id" `Quick test_session_id_ascii;
    Alcotest.test_case "double init" `Quick test_double_init;
    Alcotest.test_case "multiple sessions" `Quick test_multiple_sessions;
    Alcotest.test_case "lifecycle isolation" `Quick test_session_lifecycle_isolation;
    Alcotest.test_case "tools before init" `Quick test_tools_before_init;
    Alcotest.test_case "post after delete" `Quick test_post_after_delete;
    Alcotest.test_case "get terminated" `Quick test_get_terminated;
    Alcotest.test_case "id in response" `Quick test_session_id_in_response;
    Alcotest.test_case "delete then delete" `Quick test_delete_then_delete;
    Alcotest.test_case "id no reuse" `Quick test_session_id_no_reuse;
    Alcotest.test_case "init delete new" `Quick test_init_then_delete_then_new;
    Alcotest.test_case "get without session" `Quick test_get_without_session;
    Alcotest.test_case "created by init" `Quick test_session_created_by_init;
    Alcotest.test_case "expired" `Quick test_expired_session;
    Alcotest.test_case "rate limit isolation" `Quick test_session_rate_limit_isolation;
    Alcotest.test_case "cancel isolation" `Quick test_cancel_isolation;
    Alcotest.test_case "different concurrent" `Quick test_different_sessions_concurrent;
    Alcotest.test_case "get A post B" `Quick test_get_session_a_post_session_b;
    Alcotest.test_case "ping before init" `Quick test_ping_before_initialized;
    Alcotest.test_case "logging before init" `Quick test_logging_before_initialized;
    Alcotest.test_case "init same session twice" `Quick test_init_same_session_error;
    Alcotest.test_case "notification no session" `Quick test_notification_no_session;
  ]);
]
