open Mcp_protocol
open Mcp_server_eio
open Helpers

let test_cancel_long_handler () =
  let clock = Eio_mock.Clock.make () in
  let cancelled = ref false in
  let handler (_ctx : Context.t) _args =
    (try Eio.Time.sleep clock 100.0
     with Eio.Cancel.Cancelled _ -> cancelled := true);
    Ok [Content.text "done"] in
  let tool = Tool_def.make ~name:"slow" ~schema:(json {|{"type":"object"}|}) ~handler () in
  let server = make_server ~tools:[tool] () in
  Eio_mock.Backend.run @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let stdin_flow = Eio_mock.Flow.make "stdin" in
  let stdout_flow = Eio_mock.Flow.make "stdout" in
  let responses = ref [] in
  Eio_mock.Flow.on_read stdin_flow [
    `Return ({|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|} ^ "\n");
    `Return ({|{"jsonrpc":"2.0","method":"notifications/initialized"}|} ^ "\n");
    `Return ({|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"slow"}}|} ^ "\n");
    `Return ({|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":10,"reason":"test"}}|} ^ "\n");
    `Raise End_of_file
  ];
  let recv = make_recv stdin_flow in
  let send_fn = make_send stdout_flow responses in
  Eio.Fiber.fork ~sw (fun () ->
    Stdio_loop.run ~sw ~server ~clock ~recv ~send:send_fn ()
  );
  Eio.Fiber.yield ();
  Eio.Fiber.yield ();
  Eio.Fiber.yield ();
  Alcotest.(check bool) "handler cancelled" true !cancelled

let test_cancel_completed_noop () =
  let p = make_dispatch () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"hi"}}}|} in
  let r = send p {|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":10}}|} in
  Alcotest.(check bool) "no response to cancel" true (r = None)

let test_cancel_unknown_id () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":999}}|} in
  Alcotest.(check bool) "no response" true (r = None)

let test_cancel_reason_logged () =
  let p = make_dispatch () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"hi"}}}|} in
  let _ = send p {|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":10,"reason":"user requested"}}|} in
  let has_cancel_log = List.exists (fun j ->
    match j with `Assoc fields ->
      (match List.assoc_opt "method" fields with
       | Some (`String "notifications/message") ->
         let params = List.assoc_opt "params" fields in
         (match params with
          | Some (`Assoc p) ->
            (match List.assoc_opt "data" p with
             | Some d -> let s = Yojson.Safe.to_string d in
               String.length s > 0 && (try ignore (Str.search_forward (Str.regexp_string "user requested") s 0); true with Not_found -> false)
             | _ -> false)
          | _ -> false)
       | _ -> false)
    | _ -> false
  ) !notifications in
  Alcotest.(check bool) "cancel reason in log" true has_cancel_log

let test_cancel_no_reason () =
  let p = make_dispatch () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"hi"}}}|} in
  let r = send p {|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":10}}|} in
  Alcotest.(check bool) "no crash, no response" true (r = None)

let tests = [
  ("cancellation", [
    Alcotest.test_case "cancel long handler" `Quick test_cancel_long_handler;
    Alcotest.test_case "cancel completed noop" `Quick test_cancel_completed_noop;
    Alcotest.test_case "cancel unknown id" `Quick test_cancel_unknown_id;
    Alcotest.test_case "cancel reason logged" `Quick test_cancel_reason_logged;
    Alcotest.test_case "cancel no reason" `Quick test_cancel_no_reason;
  ]);
]
