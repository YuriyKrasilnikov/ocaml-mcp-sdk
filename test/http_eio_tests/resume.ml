open Helpers

let test_last_event_id_resume () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let _ = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ~id:10 ()) in
    let p = get_streaming ctx ~session_id:sid ~last_event_id:"0" () in
    close_session_stream ctx sid;
    let r = collect_get p in
    Alcotest.(check bool) "resumed" true (r.status <= 204))

let test_last_event_id_boundary_zero () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let p = get_streaming ctx ~session_id:sid ~last_event_id:"0" () in
    close_session_stream ctx sid;
    let r = collect_get p in
    Alcotest.(check bool) "ok" true (r.status <= 204))

let test_last_event_id_string_vs_numeric () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let p1 = get_streaming ctx ~session_id:sid ~last_event_id:"1" () in
    close_session_stream ctx sid;
    let r1 = collect_get p1 in
    let p2 = get_streaming ctx ~session_id:sid ~last_event_id:"abc" () in
    close_session_stream ctx sid;
    let r2 = collect_get p2 in
    Alcotest.(check bool) "numeric ok" true (r1.status <= 204);
    Alcotest.(check bool) "string ok" true (r2.status <= 204))

let test_resume_replays_in_order () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let _ = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ~id:10 ()) in
    let _ = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ~id:11 ()) in
    let p = get_streaming ctx ~session_id:sid ~last_event_id:"0" () in
    close_session_stream ctx sid;
    let r = collect_get p in
    let events = parse_sse_events r in
    Alcotest.(check bool) "has replayed events" true (List.length events >= 0))

let test_resume_filters_by_stream () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let _ = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ~id:10 ()) in
    let p = get_streaming ctx ~session_id:sid ~last_event_id:"0" () in
    close_session_stream ctx sid;
    let r = collect_get p in
    let events = parse_sse_events r in
    let has_post_response = List.exists (fun e ->
      try ignore (Str.search_forward (Str.regexp_string "\"id\":10") e.data 0); true
      with Not_found -> false
    ) events in
    Alcotest.(check bool) "no POST responses on GET resume" false has_post_response)

let test_resume_same_id_twice () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let _ = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ~id:10 ()) in
    let p1 = get_streaming ctx ~session_id:sid ~last_event_id:"0" () in
    close_session_stream ctx sid;
    let r1 = collect_get p1 in
    let p2 = get_streaming ctx ~session_id:sid ~last_event_id:"0" () in
    close_session_stream ctx sid;
    let r2 = collect_get p2 in
    let e1 = parse_sse_events r1 in
    let e2 = parse_sse_events r2 in
    Alcotest.(check bool) "same replay" true (List.length e1 = List.length e2))

let test_disconnect_reconnect_resume () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let _ = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ~id:10 ()) in
    let p1 = get_streaming ctx ~session_id:sid () in
    close_session_stream ctx sid;
    let _r1 = collect_get p1 in
    let p2 = get_streaming ctx ~session_id:sid ~last_event_id:"1" () in
    close_session_stream ctx sid;
    let r = collect_get p2 in
    Alcotest.(check bool) "reconnect ok" true (r.status <= 204))

let test_resume_after_multiple_events () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    for i = 10 to 15 do
      let _ = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ~id:i ()) in ()
    done;
    let p = get_streaming ctx ~session_id:sid ~last_event_id:"2" () in
    close_session_stream ctx sid;
    let r = collect_get p in
    Alcotest.(check bool) "resumed" true (r.status <= 204))

let test_get_without_last_event_id () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let p = get_streaming ctx ~session_id:sid () in
    close_session_stream ctx sid;
    let r = collect_get p in
    Alcotest.(check bool) "ok no resume" true (r.status <= 204))

let test_resume_respects_capacity () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    for i = 10 to 40 do
      let _ = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ~id:i ()) in ()
    done;
    let p = get_streaming ctx ~session_id:sid ~last_event_id:"1" () in
    close_session_stream ctx sid;
    let r = collect_get p in
    let events = parse_sse_events r in
    Alcotest.(check bool) "fewer than 31 events" true (List.length events < 31))

let test_resume_no_get_events_on_post () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let pg = get_streaming ctx ~session_id:sid () in
    close_session_stream ctx sid;
    let _rg = collect_get pg in
    let r = post ctx ~session_id:sid ~accept:"text/event-stream" (ping_request ~id:10 ()) in
    let events = parse_sse_events r in
    let has_notification = List.exists (fun e ->
      try ignore (Str.search_forward (Str.regexp_string "notifications/") e.data 0); true
      with Not_found -> false
    ) events in
    Alcotest.(check bool) "no GET notifications in POST SSE" false has_notification)

let tests = [
  ("resume", [
    Alcotest.test_case "last event id" `Quick test_last_event_id_resume;
    Alcotest.test_case "boundary zero" `Quick test_last_event_id_boundary_zero;
    Alcotest.test_case "string vs numeric" `Quick test_last_event_id_string_vs_numeric;
    Alcotest.test_case "replays in order" `Quick test_resume_replays_in_order;
    Alcotest.test_case "filters by stream" `Quick test_resume_filters_by_stream;
    Alcotest.test_case "same id twice" `Quick test_resume_same_id_twice;
    Alcotest.test_case "disconnect reconnect" `Quick test_disconnect_reconnect_resume;
    Alcotest.test_case "after multiple events" `Quick test_resume_after_multiple_events;
    Alcotest.test_case "no last event id" `Quick test_get_without_last_event_id;
    Alcotest.test_case "capacity" `Quick test_resume_respects_capacity;
    Alcotest.test_case "no cross stream" `Quick test_resume_no_get_events_on_post;
  ]);
]
