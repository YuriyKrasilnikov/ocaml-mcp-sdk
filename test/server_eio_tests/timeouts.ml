open Mcp_protocol
open Mcp_server_eio
open Helpers

let make_stdio_test_env ~server ~clock input_lines =
  let responses = ref [] in
  Eio_mock.Backend.run @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let stdin_flow = Eio_mock.Flow.make "stdin" in
  let stdout_flow = Eio_mock.Flow.make "stdout" in
  let actions = List.map (fun l -> `Return (l ^ "\n")) input_lines @ [`Raise End_of_file] in
  Eio_mock.Flow.on_read stdin_flow actions;
  let reader = Eio.Buf_read.of_flow ~max_size:(10*1024*1024) stdin_flow in
  let recv () : Transport.recv_result =
    try
      let line = Eio.Buf_read.line reader in
      match Framing.decode line with Some j -> Message j | None -> Parse_error line
    with End_of_file -> Closed in
  let send_fn j : Transport.send_result =
    responses := j :: !responses;
    Eio.Flow.copy_string (Framing.encode j) stdout_flow; Ok () in
  Eio.Fiber.fork ~sw (fun () ->
    Stdio_loop.run ~sw ~server ~clock ~recv ~send:send_fn ()
  );
  Eio.Fiber.yield ();
  Eio_mock.Clock.set_time clock 31.0;
  Eio.Fiber.yield ();
  Eio.Fiber.yield ();
  !responses

let init_lines = [
  {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|};
  {|{"jsonrpc":"2.0","method":"notifications/initialized"}|};
]

let has_error_response responses =
  List.exists (fun j ->
    match j with `Assoc fields ->
      (match List.assoc_opt "error" fields with Some _ -> true | _ -> false)
    | _ -> false
  ) responses

let has_result_with_content responses =
  List.exists (fun j ->
    match j with `Assoc fields ->
      (match List.assoc_opt "result" fields with
       | Some (`Assoc r) ->
         (match List.assoc_opt "content" r with Some _ -> true | _ -> false)
       | _ -> false)
    | _ -> false
  ) responses

let test_request_timeout () =
  let clock = Eio_mock.Clock.make () in
  let server = make_server ~tools:[
    Tool_def.make ~name:"sleeper" ~schema:(json {|{"type":"object"}|})
      ~handler:(fun _ctx _args ->
        Eio.Time.sleep clock 100.0;
        Ok [Content.text "done"]) ()
  ] () in
  let responses = make_stdio_test_env ~server ~clock
    (init_lines @ [{|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"sleeper"}}|}]) in
  Alcotest.(check bool) "timeout error response" true (has_error_response responses)

let test_progress_resets_timeout () =
  let clock = Eio_mock.Clock.make () in
  let server = make_server ~tools:[
    Tool_def.make ~name:"slow_progress" ~schema:(json {|{"type":"object"}|})
      ~handler:(fun (ctx : Context.t) _args ->
        Eio.Time.sleep clock 15.0;
        Context.report_progress ctx ~progress:0.5 ();
        Eio.Time.sleep clock 10.0;
        Ok [Content.text "done"]) ()
  ] () in
  let responses = ref [] in
  Eio_mock.Backend.run @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let stdin_flow = Eio_mock.Flow.make "stdin" in
  let stdout_flow = Eio_mock.Flow.make "stdout" in
  let lines = init_lines @ [{|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"slow_progress","_meta":{"progressToken":1}}}|}] in
  let actions = List.map (fun l -> `Return (l ^ "\n")) lines @ [`Raise End_of_file] in
  Eio_mock.Flow.on_read stdin_flow actions;
  let reader = Eio.Buf_read.of_flow ~max_size:(10*1024*1024) stdin_flow in
  let recv () : Transport.recv_result =
    try
      let line = Eio.Buf_read.line reader in
      match Framing.decode line with Some j -> Message j | None -> Parse_error line
    with End_of_file -> Closed in
  let send_fn j : Transport.send_result =
    responses := j :: !responses;
    Eio.Flow.copy_string (Framing.encode j) stdout_flow; Ok () in
  Eio.Fiber.fork ~sw (fun () ->
    Stdio_loop.run ~sw ~server ~clock ~recv ~send:send_fn ()
  );
  Eio.Fiber.yield ();
  Eio_mock.Clock.set_time clock 15.0;
  Eio.Fiber.yield ();
  Eio.Fiber.yield ();
  Eio_mock.Clock.set_time clock 25.0;
  Eio.Fiber.yield ();
  Eio.Fiber.yield ();
  Alcotest.(check bool) "completed with result" true (has_result_with_content !responses)

let test_max_timeout_enforced () =
  let clock = Eio_mock.Clock.make () in
  let server = make_server ~tools:[
    Tool_def.make ~name:"forever" ~schema:(json {|{"type":"object"}|})
      ~handler:(fun (ctx : Context.t) _args ->
        let rec loop n =
          Eio.Time.sleep clock 20.0;
          Context.report_progress ctx ~progress:(Float.of_int n /. 100.0) ();
          if n < 50 then loop (n + 1)
        in
        loop 1;
        Ok [Content.text "done"]) ()
  ] () in
  let responses = make_stdio_test_env ~server ~clock
    (init_lines @ [{|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"forever","_meta":{"progressToken":1}}}|}]) in
  Alcotest.(check bool) "max timeout enforced" true (has_error_response responses)

let test_per_request_timeout () =
  let clock = Eio_mock.Clock.make () in
  let server = make_server ~tools:[
    Tool_def.make ~name:"fast" ~schema:(json {|{"type":"object"}|})
      ~handler:(fun _ctx _args -> Ok [Content.text "fast"]) ();
    Tool_def.make ~name:"slow" ~schema:(json {|{"type":"object"}|})
      ~handler:(fun _ctx _args ->
        Eio.Time.sleep clock 100.0;
        Ok [Content.text "slow"]) ()
  ] () in
  let responses = make_stdio_test_env ~server ~clock
    (init_lines @ [
      {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"fast"}}|};
      {|{"jsonrpc":"2.0","id":11,"method":"tools/call","params":{"name":"slow"}}|};
    ]) in
  let has_fast_result = List.exists (fun j ->
    match j with `Assoc fields ->
      (match List.assoc_opt "id" fields, List.assoc_opt "result" fields with
       | Some (`Int 10), Some _ -> true | _ -> false)
    | _ -> false
  ) responses in
  let has_slow_error = List.exists (fun j ->
    match j with `Assoc fields ->
      (match List.assoc_opt "id" fields, List.assoc_opt "error" fields with
       | Some (`Int 11), Some _ -> true | _ -> false)
    | _ -> false
  ) responses in
  Alcotest.(check bool) "fast completed" true has_fast_result;
  Alcotest.(check bool) "slow timed out" true has_slow_error

let tests = [
  ("timeouts", [
    Alcotest.test_case "request timeout" `Quick test_request_timeout;
    Alcotest.test_case "progress resets timeout" `Quick test_progress_resets_timeout;
    Alcotest.test_case "max timeout" `Quick test_max_timeout_enforced;
    Alcotest.test_case "per-request timeout" `Quick test_per_request_timeout;
  ]);
]
