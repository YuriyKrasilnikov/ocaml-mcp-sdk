open Helpers

let test_allowed_origin () =
  with_server ~allowed_origins:["http://localhost"] ~server:(make_server ()) (fun ctx ->
    let r = post ctx ~origin:"http://localhost" init_request in
    Alcotest.(check int) "200" 200 r.status)

let test_wrong_origin () =
  with_server ~allowed_origins:["http://localhost"] ~server:(make_server ()) (fun ctx ->
    let r = post ctx ~origin:"http://evil.com" init_request in
    Alcotest.(check int) "403" 403 r.status)

let test_missing_origin () =
  with_server ~server:(make_server ()) (fun ctx ->
    let headers = [("Content-Type", "application/json")] in
    let raw = build_raw_request ~method_:"POST" ~path:"/mcp" ~headers ~body:init_request in
    let r = send_request ctx raw in
    Alcotest.(check int) "403" 403 r.status)

let test_origin_with_port () =
  with_server ~allowed_origins:["http://localhost:3000"] ~server:(make_server ()) (fun ctx ->
    let r = post ctx ~origin:"http://localhost:3000" init_request in
    Alcotest.(check int) "200" 200 r.status)

let test_origin_https () =
  with_server ~allowed_origins:["https://example.com"] ~server:(make_server ()) (fun ctx ->
    let r = post ctx ~origin:"https://example.com" init_request in
    Alcotest.(check int) "200" 200 r.status)

let test_origin_http_vs_https () =
  with_server ~allowed_origins:["https://example.com"] ~server:(make_server ()) (fun ctx ->
    let r = post ctx ~origin:"http://example.com" init_request in
    Alcotest.(check int) "403" 403 r.status)

let test_multiple_allowed () =
  with_server ~allowed_origins:["http://a.com"; "http://b.com"] ~server:(make_server ()) (fun ctx ->
    let r1 = post ctx ~origin:"http://a.com" init_request in
    Alcotest.(check int) "a ok" 200 r1.status)

let test_origin_long_string () =
  with_server ~allowed_origins:["http://localhost"] ~server:(make_server ()) (fun ctx ->
    let long = "http://" ^ String.make 10000 'x' ^ ".com" in
    let r = post ctx ~origin:long init_request in
    Alcotest.(check int) "403" 403 r.status)

let test_empty_allowed_origins () =
  with_server ~allowed_origins:[] ~server:(make_server ()) (fun ctx ->
    let r = post ctx ~origin:"http://localhost" init_request in
    Alcotest.(check int) "403" 403 r.status)

let test_cors_headers () =
  with_server ~server:(make_server ()) (fun ctx ->
    let sid = init_session ctx in
    let r = post ctx ~session_id:sid (ping_request ()) in
    Alcotest.(check int) "200" 200 r.status)

let test_origin_not_in_list () =
  with_server ~allowed_origins:["http://good.com"] ~server:(make_server ()) (fun ctx ->
    let r = post ctx ~origin:"http://bad.com" init_request in
    Alcotest.(check int) "403" 403 r.status)

let tests = [
  ("origin", [
    Alcotest.test_case "allowed" `Quick test_allowed_origin;
    Alcotest.test_case "wrong" `Quick test_wrong_origin;
    Alcotest.test_case "missing" `Quick test_missing_origin;
    Alcotest.test_case "with port" `Quick test_origin_with_port;
    Alcotest.test_case "https" `Quick test_origin_https;
    Alcotest.test_case "http vs https" `Quick test_origin_http_vs_https;
    Alcotest.test_case "multiple allowed" `Quick test_multiple_allowed;
    Alcotest.test_case "long string" `Quick test_origin_long_string;
    Alcotest.test_case "empty allowed" `Quick test_empty_allowed_origins;
    Alcotest.test_case "cors headers" `Quick test_cors_headers;
    Alcotest.test_case "not in list" `Quick test_origin_not_in_list;
  ]);
]
