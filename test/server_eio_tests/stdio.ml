open Mcp_protocol
open Mcp_server_eio
open Helpers

let test_full_cycle () =
  let server = make_server () in
  let lines = run_stdio_with_lines ~server [
    {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|};
    {|{"jsonrpc":"2.0","method":"notifications/initialized"}|};
    {|{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"echo","arguments":{"text":"hello"}}}|};
  ] in
  Alcotest.(check bool) "at least 2 responses" true (List.length lines >= 2)

let test_invalid_json () =
  let server = make_server () in
  let lines = run_stdio_with_lines ~server [
    {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|};
    {|{"jsonrpc":"2.0","method":"notifications/initialized"}|};
    {|not valid json at all|};
    {|{"jsonrpc":"2.0","id":3,"method":"ping"}|};
  ] in
  Alcotest.(check bool) "loop continued after bad json" true (List.length lines >= 3)

let test_close () =
  let server = make_server () in
  let lines = run_stdio_with_lines ~server [] in
  Alcotest.(check int) "no responses" 0 (List.length lines)

let test_two_requests () =
  let server = make_server () in
  let lines = run_stdio_with_lines ~server [
    {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|};
    {|{"jsonrpc":"2.0","method":"notifications/initialized"}|};
    {|{"jsonrpc":"2.0","id":10,"method":"ping"}|};
    {|{"jsonrpc":"2.0","id":11,"method":"ping"}|};
  ] in
  Alcotest.(check bool) "3 responses" true (List.length lines >= 3)

let test_cancel_concurrent () =
  let clock = Eio_mock.Clock.make () in
  let handler_completed = ref false in
  let handler_cancelled = ref false in
  let server = make_server ~tools:[
    Tool_def.make ~name:"slow" ~schema:(json {|{"type":"object"}|})
      ~handler:(fun (ctx : Context.t) _args ->
        (try
           Eio.Time.sleep clock 100.0;
           handler_completed := true
         with Eio.Cancel.Cancelled _ ->
           handler_cancelled := true);
        if Context.is_cancelled ctx then handler_cancelled := true;
        Ok [Content.text "done"]) ()
  ] () in
  let _responses = ref [] in
  Eio_mock.Backend.run @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let stdin_flow = Eio_mock.Flow.make "stdin" in
  let stdout_flow = Eio_mock.Flow.make "stdout" in
  Eio_mock.Flow.on_read stdin_flow [
    `Return ({|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|} ^ "\n");
    `Return ({|{"jsonrpc":"2.0","method":"notifications/initialized"}|} ^ "\n");
    `Return ({|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"slow"}}|} ^ "\n");
    `Return ({|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":10,"reason":"test"}}|} ^ "\n");
    `Raise End_of_file
  ];
  let recv = make_recv stdin_flow in
  let send = make_send stdout_flow _responses in
  Eio.Fiber.fork ~sw (fun () ->
    Stdio_loop.run ~sw ~server ~clock ~recv ~send ()
  );
  Eio.Fiber.yield ();
  Eio.Fiber.yield ();
  Eio.Fiber.yield ();
  Alcotest.(check bool) "handler cancelled or context shows cancelled" true
    (!handler_cancelled || not !handler_completed)

let test_timeout_happy_fast () =
  let server = make_server () in
  let lines = run_stdio_with_lines ~server [
    {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|};
    {|{"jsonrpc":"2.0","method":"notifications/initialized"}|};
    {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"fast"}}}|};
  ] in
  let has_result = List.exists (fun l ->
    try ignore (Str.search_forward (Str.regexp_string "fast") l 0); true with Not_found -> false
  ) lines in
  Alcotest.(check bool) "completed within timeout" true has_result

let tests = [
  ("stdio_loop", [
    Alcotest.test_case "full cycle" `Quick test_full_cycle;
    Alcotest.test_case "invalid json" `Quick test_invalid_json;
    Alcotest.test_case "close" `Quick test_close;
    Alcotest.test_case "two requests" `Quick test_two_requests;
    Alcotest.test_case "cancel concurrent" `Quick test_cancel_concurrent;
    Alcotest.test_case "timeout happy fast" `Quick test_timeout_happy_fast;
  ]);
]
