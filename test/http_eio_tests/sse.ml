open Helpers

let test_sse_response () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"text/event-stream"
      (tools_call_request "echo" {|{"text":"hi"}|}) in
    let events = parse_sse_events r in
    Alcotest.(check bool) "has events" true (List.length events >= 1))

let test_sse_stream_get () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let p = get_streaming ctx ~session_id:sid () in
    close_session_stream ctx sid;
    let r = collect_get p in
    Alcotest.(check bool) "event-stream" true (header_contains r "content-type" "event-stream"))

let test_sse_event_data_json () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ()) in
    let events = parse_sse_events r in
    List.iter (fun e ->
      match Yojson.Safe.from_string e.data with
      | _ -> ()
      | exception _ -> Alcotest.fail "SSE data not valid JSON"
    ) events)

let test_sse_event_has_id () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ()) in
    let events = parse_sse_events r in
    List.iter (fun e ->
      Alcotest.(check bool) "has id" true (e.id <> None)
    ) events)

let test_sse_event_type_message () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ()) in
    let events = parse_sse_events r in
    List.iter (fun e ->
      Alcotest.(check (option string)) "event type" (Some "message") e.event_type
    ) events)

let test_sse_multiple_events () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let batch = {|[{"jsonrpc":"2.0","id":10,"method":"ping"},{"jsonrpc":"2.0","id":11,"method":"ping"}]|} in
    let r = post ctx ~session_id:sid ~accept:"text/event-stream" batch in
    let events = parse_sse_events r in
    Alcotest.(check bool) "multiple events" true (List.length events >= 2))

let test_sse_tool_result () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"text/event-stream"
      (tools_call_request "echo" {|{"text":"hello"}|}) in
    let events = parse_sse_events r in
    let has_result = List.exists (fun e ->
      try ignore (Str.search_forward (Str.regexp_string "result") e.data 0); true
      with Not_found -> false
    ) events in
    Alcotest.(check bool) "has result" true has_result)

let test_sse_error_event () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"text/event-stream"
      {|{"jsonrpc":"2.0","id":10,"method":"custom/unknown"}|} in
    let events = parse_sse_events r in
    let has_error = List.exists (fun e ->
      try ignore (Str.search_forward (Str.regexp_string "error") e.data 0); true
      with Not_found -> false
    ) events in
    Alcotest.(check bool) "has error" true has_error)

let test_sse_keepalive () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let p = get_streaming ctx ~session_id:sid () in
    Eio.Fiber.yield ();
    Eio_mock.Clock.set_time ctx.clock 31.0;
    Eio.Fiber.yield ();
    Eio.Fiber.yield ();
    close_session_stream ctx sid;
    let r = collect_get p in
    let has_comment = try ignore (Str.search_forward (Str.regexp_string ":") r.body 0); true
      with Not_found -> false in
    Alcotest.(check bool) "has keepalive comment" true has_comment)

let test_sse_get_vs_post () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r_post = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ~id:10 ()) in
    let p = get_streaming ctx ~session_id:sid () in
    close_session_stream ctx sid;
    let r_get = collect_get p in
    Alcotest.(check int) "post 200" 200 r_post.status;
    Alcotest.(check bool) "get has sse" true (r_get.status = 200 || r_get.status = 204))

let test_sse_client_disconnect () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let p1 = get_streaming ctx ~session_id:sid () in
    close_session_stream ctx sid;
    let _r1 = collect_get p1 in
    let p2 = get_streaming ctx ~session_id:sid () in
    close_session_stream ctx sid;
    let r2 = collect_get p2 in
    Alcotest.(check bool) "reconnect ok" true (r2.status <= 204))

let test_sse_notification_on_get () =
  let handler (ctx : Mcp_server_eio.Context.t) _args =
    Mcp_server_eio.Context.log ctx ~level:Mcp_protocol.Logging_level.Info
      ~data:(`String "test notification") ();
    Ok [Mcp_protocol.Content.text "ok"] in
  let tool = Mcp_server_eio.Tool_def.make ~name:"notifier"
    ~schema:(json {|{"type":"object"}|}) ~handler () in
  with_server ~server:(make_server ~tools:[tool] ()) (fun ctx ->
    let sid = init_session ctx in
    let p = get_streaming ctx ~session_id:sid () in
    Eio.Fiber.yield ();
    let _ = post ctx ~session_id:sid (tools_call_request "notifier" "{}") in
    Eio.Fiber.yield ();
    close_session_stream ctx sid;
    let r = collect_get p in
    let events = parse_sse_events r in
    let has_notification = List.exists (fun e ->
      try ignore (Str.search_forward (Str.regexp_string "notification") e.data 0); true
      with Not_found -> false
    ) events in
    Alcotest.(check bool) "GET has notification" true has_notification)

let test_sse_post_response_not_on_get () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let _ = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ~id:10 ()) in
    let p = get_streaming ctx ~session_id:sid () in
    close_session_stream ctx sid;
    let r = collect_get p in
    let events = parse_sse_events r in
    let has_ping_response = List.exists (fun e ->
      try ignore (Str.search_forward (Str.regexp_string "\"id\":10") e.data 0); true
      with Not_found -> false
    ) events in
    Alcotest.(check bool) "GET has no POST response" false has_ping_response)

let test_sse_event_id_format () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ()) in
    let events = parse_sse_events r in
    List.iter (fun e ->
      match e.id with
      | Some id -> Alcotest.(check bool) "numeric id" true (try ignore (int_of_string id); true with _ -> false)
      | None -> Alcotest.fail "no id"
    ) events)

let test_sse_progress_events () =
  let progress_handler (ctx : Mcp_server_eio.Context.t) _args =
    Mcp_server_eio.Context.report_progress ctx ~progress:0.5 ();
    Ok [Mcp_protocol.Content.text "done"] in
  let tool = Mcp_server_eio.Tool_def.make ~name:"prog"
    ~schema:(json {|{"type":"object"}|}) ~handler:progress_handler () in
  with_server ~server:(make_server ~tools:[tool] ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"text/event-stream"
      {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"prog","_meta":{"progressToken":1}}}|} in
    let events = parse_sse_events r in
    Alcotest.(check bool) "has events" true (List.length events >= 1))

let test_sse_idempotent_get () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let p1 = get_streaming ctx ~session_id:sid () in
    close_session_stream ctx sid;
    let r1 = collect_get p1 in
    let p2 = get_streaming ctx ~session_id:sid () in
    close_session_stream ctx sid;
    let r2 = collect_get p2 in
    Alcotest.(check bool) "both ok" true (r1.status <= 204 && r2.status <= 204))

let test_sse_same_request_twice () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r1 = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ~id:10 ()) in
    let r2 = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ~id:11 ()) in
    Alcotest.(check int) "r1 200" 200 r1.status;
    Alcotest.(check int) "r2 200" 200 r2.status)

let test_get_reconnect () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let p1 = get_streaming ctx ~session_id:sid () in
    close_session_stream ctx sid;
    let _r1 = collect_get p1 in
    let p2 = get_streaming ctx ~session_id:sid () in
    close_session_stream ctx sid;
    let r2 = collect_get p2 in
    Alcotest.(check bool) "reconnect ok" true (r2.status <= 204))

let test_sse_resource_result () =
  let resource_read _ctx uri = Ok [Mcp_protocol.Resource_contents.text ~uri "data"] in
  with_server ~server:(make_server ~resource_read ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"text/event-stream"
      {|{"jsonrpc":"2.0","id":10,"method":"resources/read","params":{"uri":"file:///x"}}|} in
    let events = parse_sse_events r in
    Alcotest.(check bool) "has result" true (List.length events >= 1))

let test_sse_notification_not_response () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid {|{"jsonrpc":"2.0","method":"notifications/roots/list_changed"}|} in
    Alcotest.(check int) "202 not SSE" 202 r.status)

let test_sse_event_ids_unique () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"text/event-stream"
      {|[{"jsonrpc":"2.0","id":10,"method":"ping"},{"jsonrpc":"2.0","id":11,"method":"ping"}]|} in
    let events = parse_sse_events r in
    let ids = List.filter_map (fun e -> e.id) events in
    let unique = List.sort_uniq String.compare ids in
    Alcotest.(check int) "unique ids" (List.length ids) (List.length unique))

let test_sse_empty_batch_response () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"text/event-stream"
      {|[{"jsonrpc":"2.0","method":"notifications/roots/list_changed"}]|} in
    Alcotest.(check int) "202" 202 r.status)

let test_sse_get_no_responses () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let _ = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ~id:10 ()) in
    let p = get_streaming ctx ~session_id:sid () in
    close_session_stream ctx sid;
    let r = collect_get p in
    let events = parse_sse_events r in
    let has_ping_response = List.exists (fun e ->
      try ignore (Str.search_forward (Str.regexp_string "\"id\":10") e.data 0); true
      with Not_found -> false
    ) events in
    Alcotest.(check bool) "GET has no POST responses" false has_ping_response)

let test_sse_post_concurrent_events () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r1 = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ~id:10 ()) in
    let r2 = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ~id:11 ()) in
    let e1 = parse_sse_events r1 in
    let e2 = parse_sse_events r2 in
    Alcotest.(check bool) "both have events" true (List.length e1 >= 1 && List.length e2 >= 1))

let test_sse_keepalive_comment () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let p = get_streaming ctx ~session_id:sid () in
    Eio.Fiber.yield ();
    Eio_mock.Clock.set_time ctx.clock 31.0;
    Eio.Fiber.yield ();
    Eio.Fiber.yield ();
    close_session_stream ctx sid;
    let r = collect_get p in
    let lines = String.split_on_char '\n' r.body in
    let has_comment = List.exists (fun l ->
      String.length l > 0 && l.[0] = ':'
    ) lines in
    Alcotest.(check bool) "has SSE comment" true has_comment)

let tests = [
  ("sse", [
    Alcotest.test_case "SSE response" `Quick test_sse_response;
    Alcotest.test_case "GET stream" `Quick test_sse_stream_get;
    Alcotest.test_case "data is JSON" `Quick test_sse_event_data_json;
    Alcotest.test_case "has id" `Quick test_sse_event_has_id;
    Alcotest.test_case "event type message" `Quick test_sse_event_type_message;
    Alcotest.test_case "multiple events" `Quick test_sse_multiple_events;
    Alcotest.test_case "tool result" `Quick test_sse_tool_result;
    Alcotest.test_case "error event" `Quick test_sse_error_event;
    Alcotest.test_case "keepalive" `Quick test_sse_keepalive;
    Alcotest.test_case "get vs post" `Quick test_sse_get_vs_post;
    Alcotest.test_case "client disconnect" `Quick test_sse_client_disconnect;
    Alcotest.test_case "notification on get" `Quick test_sse_notification_on_get;
    Alcotest.test_case "post not on get" `Quick test_sse_post_response_not_on_get;
    Alcotest.test_case "event id format" `Quick test_sse_event_id_format;
    Alcotest.test_case "progress events" `Quick test_sse_progress_events;
    Alcotest.test_case "idempotent get" `Quick test_sse_idempotent_get;
    Alcotest.test_case "same request twice" `Quick test_sse_same_request_twice;
    Alcotest.test_case "get reconnect" `Quick test_get_reconnect;
    Alcotest.test_case "resource result" `Quick test_sse_resource_result;
    Alcotest.test_case "notif not response" `Quick test_sse_notification_not_response;
    Alcotest.test_case "unique event ids" `Quick test_sse_event_ids_unique;
    Alcotest.test_case "empty batch" `Quick test_sse_empty_batch_response;
    Alcotest.test_case "GET no responses" `Quick test_sse_get_no_responses;
    Alcotest.test_case "concurrent events" `Quick test_sse_post_concurrent_events;
    Alcotest.test_case "keepalive comment" `Quick test_sse_keepalive_comment;
  ]);
]
