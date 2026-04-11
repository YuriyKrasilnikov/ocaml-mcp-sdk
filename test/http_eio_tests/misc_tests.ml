open Helpers

let test_put_405 () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = request ctx ~method_:"PUT" () in
    Alcotest.(check int) "405" 405 r.status)

let test_patch_405 () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = request ctx ~method_:"PATCH" () in
    Alcotest.(check int) "405" 405 r.status)

let test_options () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = request ctx ~method_:"OPTIONS" () in
    Alcotest.(check int) "200" 200 r.status;
    let allow = get_header r "allow" in
    Alcotest.(check bool) "has allow" true (allow <> None))

let test_options_allow_methods () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = request ctx ~method_:"OPTIONS" () in
    let allow = match get_header r "allow" with Some s -> s | None -> "" in
    Alcotest.(check bool) "GET" true (try ignore (Str.search_forward (Str.regexp_string "GET") allow 0); true with Not_found -> false);
    Alcotest.(check bool) "POST" true (try ignore (Str.search_forward (Str.regexp_string "POST") allow 0); true with Not_found -> false);
    Alcotest.(check bool) "DELETE" true (try ignore (Str.search_forward (Str.regexp_string "DELETE") allow 0); true with Not_found -> false))

let test_4xx_json_body () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = post ctx ~session_id:"nonexistent" (ping_request ()) in
    Alcotest.(check bool) "4xx" true (r.status >= 400);
    if String.length r.body > 0 then
      (match Yojson.Safe.from_string r.body with _ -> () | exception _ -> Alcotest.fail "body not JSON"))

let test_content_type_same_twice () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r1 = post ctx ~session_id:sid ~content_type:"application/json" (ping_request ~id:10 ()) in
    let r2 = post ctx ~session_id:sid ~content_type:"application/json" (ping_request ~id:11 ()) in
    Alcotest.(check int) "r1 200" 200 r1.status;
    Alcotest.(check int) "r2 200" 200 r2.status)

let test_wrong_path_404 () =
  with_server ~server:(make_server ()) (fun ctx ->
    let headers = [("Origin", "http://localhost")] in
    let raw = build_raw_request ~method_:"GET" ~path:"/other" ~headers ~body:"" in
    let r = send_request ctx raw in
    Alcotest.(check int) "404" 404 r.status)

let test_head_405_method () =
  with_server ~server:(make_server ()) (fun ctx ->
    let r = request ctx ~method_:"HEAD" () in
    Alcotest.(check int) "405" 405 r.status)

let test_post_response_no_pending () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid {|{"jsonrpc":"2.0","method":"notifications/roots/list_changed"}|} in
    Alcotest.(check int) "202" 202 r.status)

let test_accept_default () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid ~accept:"*/*" (ping_request ()) in
    Alcotest.(check int) "200" 200 r.status)

let tests = [
  ("http misc", [
    Alcotest.test_case "PUT 405" `Quick test_put_405;
    Alcotest.test_case "PATCH 405" `Quick test_patch_405;
    Alcotest.test_case "OPTIONS" `Quick test_options;
    Alcotest.test_case "OPTIONS methods" `Quick test_options_allow_methods;
    Alcotest.test_case "4xx JSON body" `Quick test_4xx_json_body;
    Alcotest.test_case "content type twice" `Quick test_content_type_same_twice;
    Alcotest.test_case "wrong path" `Quick test_wrong_path_404;
    Alcotest.test_case "HEAD 405" `Quick test_head_405_method;
    Alcotest.test_case "no pending 202" `Quick test_post_response_no_pending;
    Alcotest.test_case "accept default" `Quick test_accept_default;
  ]);
]
