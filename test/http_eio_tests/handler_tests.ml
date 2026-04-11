open Helpers

let test_post_init () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = post ctx init_request in
    Alcotest.(check int) "200" 200 r.status)

let test_post_ping () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid (ping_request ()) in
    Alcotest.(check int) "200" 200 r.status)

let test_post_tools_list () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid (tools_list_request ()) in
    Alcotest.(check int) "200" 200 r.status)

let test_post_notification_202 () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid {|{"jsonrpc":"2.0","method":"notifications/roots/list_changed"}|} in
    Alcotest.(check int) "202" 202 r.status)

let test_post_batch () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let batch = {|[{"jsonrpc":"2.0","id":10,"method":"ping"},{"jsonrpc":"2.0","id":11,"method":"ping"}]|} in
    let r = post ctx ~session_id:sid batch in
    Alcotest.(check int) "200" 200 r.status)

let test_post_invalid_json () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid "not json at all" in
    Alcotest.(check bool) "4xx" true (r.status >= 400))

let test_head_405 () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = request ctx ~method_:"HEAD" () in
    Alcotest.(check int) "405" 405 r.status)

let test_post_notif_invalid () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid "{{bad json}}" in
    Alcotest.(check bool) "4xx" true (r.status >= 400))

let test_post_wrong_content_type () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~content_type:"text/plain" (ping_request ()) in
    Alcotest.(check int) "415" 415 r.status)

let test_post_no_accept () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"" (ping_request ()) in
    Alcotest.(check int) "200" 200 r.status)

let test_post_unknown_tool () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid (tools_call_request "nonexistent" "{}") in
    Alcotest.(check int) "200" 200 r.status;
    let events = parse_sse_events r in
    let has_error = List.exists (fun e ->
      try ignore (Str.search_forward (Str.regexp_string "error") e.data 0); true
      with Not_found -> false
    ) events in
    Alcotest.(check bool) "error in SSE" true has_error)

let test_post_wrong_path () =
  with_server ~server:(make_server ()) (fun ctx ->
    let headers = [("Origin", "http://localhost"); ("Content-Type", "application/json")] in
    let raw = build_raw_request ~method_:"POST" ~path:"/other" ~headers ~body:"{}" in
    let r = send_request ctx raw in
    Alcotest.(check int) "404" 404 r.status)

let test_post_empty_body () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid "" in
    Alcotest.(check bool) "4xx" true (r.status >= 400))

let test_post_batch_all_invalid () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid {|[{"jsonrpc":"2.0","id":1,"method":"custom/bad"},{"jsonrpc":"2.0","id":2,"method":"custom/bad2"}]|} in
    Alcotest.(check int) "200" 200 r.status)

let test_post_batch_single () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid {|[{"jsonrpc":"2.0","id":10,"method":"ping"}]|} in
    Alcotest.(check int) "200" 200 r.status)

let test_post_batch_mixed () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid {|[{"jsonrpc":"2.0","id":10,"method":"ping"},{"jsonrpc":"2.0","method":"notifications/roots/list_changed"}]|} in
    Alcotest.(check int) "200" 200 r.status)

let test_post_large_body () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let large = Printf.sprintf {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"%s"}}}|} (String.make 10000 'x') in
    let r = post ctx ~session_id:sid large in
    Alcotest.(check int) "200" 200 r.status)

let test_accept_json () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"application/json" (ping_request ()) in
    Alcotest.(check int) "200" 200 r.status;
    Alcotest.(check bool) "json content type" true (header_contains r "content-type" "json"))

let test_accept_sse () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ()) in
    Alcotest.(check int) "200" 200 r.status;
    Alcotest.(check bool) "sse content type" true (header_contains r "content-type" "event-stream"))

let test_post_large_batch () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let items = List.init 50 (fun i ->
      Printf.sprintf {|{"jsonrpc":"2.0","id":%d,"method":"ping"}|} (100+i)) in
    let batch = "[" ^ String.concat "," items ^ "]" in
    let r = post ctx ~session_id:sid batch in
    Alcotest.(check int) "200" 200 r.status)

let test_post_extra_headers () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let headers = [
      ("Origin", "http://localhost"); ("Content-Type", "application/json");
      ("Accept", "text/event-stream"); ("Mcp-Session-Id", sid);
      ("X-Custom", "ignored")
    ] in
    let raw = build_raw_request ~method_:"POST" ~path:"/mcp" ~headers ~body:(ping_request ()) in
    let r = send_request ctx raw in
    Alcotest.(check int) "200" 200 r.status)

let test_content_type_charset () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~content_type:"application/json; charset=utf-8" (ping_request ()) in
    Alcotest.(check int) "200" 200 r.status)

let test_batch_all_notifications () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid {|[{"jsonrpc":"2.0","method":"notifications/roots/list_changed"},{"jsonrpc":"2.0","method":"notifications/roots/list_changed"}]|} in
    Alcotest.(check int) "202" 202 r.status)

let test_int_vs_string_id () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r1 = post ctx ~session_id:sid {|{"jsonrpc":"2.0","id":42,"method":"ping"}|} in
    let r2 = post ctx ~session_id:sid {|{"jsonrpc":"2.0","id":"abc","method":"ping"}|} in
    Alcotest.(check int) "r1 200" 200 r1.status;
    Alcotest.(check int) "r2 200" 200 r2.status)

let test_response_has_jsonrpc () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"application/json" (ping_request ()) in
    Alcotest.(check bool) "has jsonrpc" true
      (try ignore (Str.search_forward (Str.regexp_string "jsonrpc") r.body 0); true with Not_found -> false))

let test_response_id_matches () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"application/json" {|{"jsonrpc":"2.0","id":99,"method":"ping"}|} in
    Alcotest.(check bool) "id 99" true
      (try ignore (Str.search_forward (Str.regexp_string "\"id\":99") r.body 0); true with Not_found -> false))

let test_batch_response_count () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"application/json"
      {|[{"jsonrpc":"2.0","id":1,"method":"ping"},{"jsonrpc":"2.0","id":2,"method":"ping"}]|} in
    let j = Yojson.Safe.from_string r.body in
    match j with `List l -> Alcotest.(check int) "2 responses" 2 (List.length l) | _ -> Alcotest.fail "expected array")

let test_error_response_format () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"application/json"
      {|{"jsonrpc":"2.0","id":1,"method":"custom/unknown"}|} in
    Alcotest.(check bool) "has error" true
      (try ignore (Str.search_forward (Str.regexp_string "\"error\"") r.body 0); true with Not_found -> false))

let test_202_no_body () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid {|{"jsonrpc":"2.0","method":"notifications/roots/list_changed"}|} in
    Alcotest.(check int) "202" 202 r.status;
    Alcotest.(check bool) "empty body" true (String.length (String.trim r.body) = 0))

let test_sequential_calls () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r1 = post ctx ~session_id:sid (tools_call_request ~id:10 "echo" {|{"text":"a"}|}) in
    let r2 = post ctx ~session_id:sid (tools_call_request ~id:11 "echo" {|{"text":"b"}|}) in
    Alcotest.(check int) "r1 200" 200 r1.status;
    Alcotest.(check int) "r2 200" 200 r2.status)

let test_error_recovery () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let _ = post ctx ~session_id:sid (tools_call_request ~id:10 "nonexistent" "{}") in
    let r = post ctx ~session_id:sid (tools_call_request ~id:11 "echo" {|{"text":"ok"}|}) in
    Alcotest.(check int) "200" 200 r.status)

let test_batch_with_init () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = post ctx {|[{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}},{"jsonrpc":"2.0","id":2,"method":"ping"}]|} in
    Alcotest.(check bool) "4xx" true (r.status >= 400))

let test_tools_call_progress () =
  let progress_handler (ctx : Mcp_server_eio.Context.t) _args =
    Mcp_server_eio.Context.report_progress ctx ~progress:0.5 ();
    Ok [Mcp_protocol.Content.text "done"] in
  let tool = Mcp_server_eio.Tool_def.make ~name:"prog" ~schema:(json {|{"type":"object"}|}) ~handler:progress_handler () in
  with_server ~server:(make_server ~tools:[tool] ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"text/event-stream"
      {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"prog","_meta":{"progressToken":1}}}|} in
    Alcotest.(check int) "200" 200 r.status)

let test_notification_then_request () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r1 = post ctx ~session_id:sid {|{"jsonrpc":"2.0","method":"notifications/roots/list_changed"}|} in
    let r2 = post ctx ~session_id:sid (ping_request ()) in
    Alcotest.(check int) "202" 202 r1.status;
    Alcotest.(check int) "200" 200 r2.status)

let test_invalid_then_valid () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let _ = post ctx ~session_id:sid "not json" in
    let r = post ctx ~session_id:sid (ping_request ()) in
    Alcotest.(check int) "200" 200 r.status)

let test_body_json_number () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid "42" in
    Alcotest.(check bool) "4xx" true (r.status >= 400))

let test_body_json_null () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid "null" in
    Alcotest.(check bool) "4xx" true (r.status >= 400))

let test_body_json_string () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid {|"hello"|} in
    Alcotest.(check bool) "4xx" true (r.status >= 400))

let test_recovery_after_bad_json () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r1 = post ctx ~session_id:sid "{{bad}}" in
    Alcotest.(check bool) "r1 4xx" true (r1.status >= 400);
    let r2 = post ctx ~session_id:sid (ping_request ()) in
    Alcotest.(check int) "r2 200" 200 r2.status)

let test_recovery_after_tool_error () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let _ = post ctx ~session_id:sid (tools_call_request ~id:10 "bad" "{}") in
    let r = post ctx ~session_id:sid (tools_call_request ~id:11 "echo" {|{"text":"ok"}|}) in
    Alcotest.(check int) "200" 200 r.status)

let test_concurrent_posts () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r1 = post ctx ~session_id:sid (ping_request ~id:10 ()) in
    let r2 = post ctx ~session_id:sid (ping_request ~id:11 ()) in
    Alcotest.(check int) "r1 200" 200 r1.status;
    Alcotest.(check int) "r2 200" 200 r2.status)

let test_init_in_batch () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = post ctx {|[{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}]|} in
    Alcotest.(check bool) "4xx" true (r.status >= 400))

let test_post_tools_call_sse () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"text/event-stream"
      (tools_call_request "echo" {|{"text":"hi"}|}) in
    Alcotest.(check int) "200" 200 r.status;
    let events = parse_sse_events r in
    Alcotest.(check bool) "has result event" true (List.length events >= 1))

let test_post_with_session_id () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid (ping_request ()) in
    Alcotest.(check int) "200" 200 r.status;
    Alcotest.(check bool) "same session id" true
      (get_header r "mcp-session-id" = Some sid))

let test_tools_before_init () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = post ctx init_request in
    let sid = match get_header r "mcp-session-id" with Some s -> s | None -> failwith "no sid" in
    let r2 = post ctx ~session_id:sid (tools_call_request "echo" {|{"text":"x"}|}) in
    Alcotest.(check bool) "error before initialized" true
      (r2.status >= 400 || (try ignore (Str.search_forward (Str.regexp_string "error") r2.body 0); true with Not_found -> false)))

let test_post_after_init () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid (ping_request ()) in
    Alcotest.(check int) "200" 200 r.status)

let test_init_delete_reinit () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid1 = init_session ctx in
    let _ = delete ctx ~session_id:sid1 () in
    let sid2 = init_session ctx in
    let r = post ctx ~session_id:sid2 (ping_request ()) in
    Alcotest.(check int) "200" 200 r.status)

let test_post_delete_post () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let _ = post ctx ~session_id:sid (ping_request ~id:10 ()) in
    let _ = delete ctx ~session_id:sid () in
    let r = post ctx ~session_id:sid (ping_request ~id:11 ()) in
    Alcotest.(check int) "404" 404 r.status)

let tests = [
  ("http handler", [
    Alcotest.test_case "POST init" `Quick test_post_init;
    Alcotest.test_case "POST ping" `Quick test_post_ping;
    Alcotest.test_case "POST tools/list" `Quick test_post_tools_list;
    Alcotest.test_case "POST notification 202" `Quick test_post_notification_202;
    Alcotest.test_case "POST batch" `Quick test_post_batch;
    Alcotest.test_case "POST invalid JSON" `Quick test_post_invalid_json;
    Alcotest.test_case "HEAD 405" `Quick test_head_405;
    Alcotest.test_case "POST notif invalid" `Quick test_post_notif_invalid;
    Alcotest.test_case "wrong Content-Type" `Quick test_post_wrong_content_type;
    Alcotest.test_case "no Accept" `Quick test_post_no_accept;
    Alcotest.test_case "unknown tool" `Quick test_post_unknown_tool;
    Alcotest.test_case "wrong path" `Quick test_post_wrong_path;
    Alcotest.test_case "empty body" `Quick test_post_empty_body;
    Alcotest.test_case "batch all invalid" `Quick test_post_batch_all_invalid;
    Alcotest.test_case "batch single" `Quick test_post_batch_single;
    Alcotest.test_case "batch mixed" `Quick test_post_batch_mixed;
    Alcotest.test_case "large body" `Quick test_post_large_body;
    Alcotest.test_case "Accept JSON" `Quick test_accept_json;
    Alcotest.test_case "Accept SSE" `Quick test_accept_sse;
    Alcotest.test_case "large batch" `Quick test_post_large_batch;
    Alcotest.test_case "extra headers" `Quick test_post_extra_headers;
    Alcotest.test_case "charset" `Quick test_content_type_charset;
    Alcotest.test_case "batch all notifs" `Quick test_batch_all_notifications;
    Alcotest.test_case "int vs string id" `Quick test_int_vs_string_id;
    Alcotest.test_case "response jsonrpc" `Quick test_response_has_jsonrpc;
    Alcotest.test_case "response id" `Quick test_response_id_matches;
    Alcotest.test_case "batch count" `Quick test_batch_response_count;
    Alcotest.test_case "error format" `Quick test_error_response_format;
    Alcotest.test_case "202 no body" `Quick test_202_no_body;
    Alcotest.test_case "sequential calls" `Quick test_sequential_calls;
    Alcotest.test_case "error recovery" `Quick test_error_recovery;
    Alcotest.test_case "batch with init" `Quick test_batch_with_init;
    Alcotest.test_case "progress" `Quick test_tools_call_progress;
    Alcotest.test_case "notif then request" `Quick test_notification_then_request;
    Alcotest.test_case "invalid then valid" `Quick test_invalid_then_valid;
    Alcotest.test_case "body number" `Quick test_body_json_number;
    Alcotest.test_case "body null" `Quick test_body_json_null;
    Alcotest.test_case "body string" `Quick test_body_json_string;
    Alcotest.test_case "recovery bad json" `Quick test_recovery_after_bad_json;
    Alcotest.test_case "recovery tool error" `Quick test_recovery_after_tool_error;
    Alcotest.test_case "concurrent posts" `Quick test_concurrent_posts;
    Alcotest.test_case "init in batch" `Quick test_init_in_batch;
    Alcotest.test_case "tools/call SSE" `Quick test_post_tools_call_sse;
    Alcotest.test_case "with session id" `Quick test_post_with_session_id;
    Alcotest.test_case "tools before init" `Quick test_tools_before_init;
    Alcotest.test_case "after init" `Quick test_post_after_init;
    Alcotest.test_case "init delete reinit" `Quick test_init_delete_reinit;
    Alcotest.test_case "post delete post" `Quick test_post_delete_post;
  ]);
]
