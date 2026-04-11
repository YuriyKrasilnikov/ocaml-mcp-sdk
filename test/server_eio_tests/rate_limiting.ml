open Mcp_protocol
open Mcp_server_eio
open Helpers

let test_tool_rate_limit () =
  let p = make_dispatch () in
  init_sequence p;
  let error_count = ref 0 in
  for i = 1 to 100 do
    let msg = Printf.sprintf {|{"jsonrpc":"2.0","id":%d,"method":"tools/call","params":{"name":"echo","arguments":{"text":"x"}}}|} (100 + i) in
    let r = send p msg in
    if is_error_response r then incr error_count
  done;
  Alcotest.(check bool) "some rejected" true (!error_count > 0)

let test_log_rate_limit () =
  let log_count = ref 0 in
  let handler (ctx : Context.t) _args =
    for _ = 1 to 100 do
      Context.log ctx ~level:Logging_level.Info ~data:(`String "spam") ()
    done;
    Ok [Content.text "ok"] in
  let tool = Tool_def.make ~name:"spammer" ~schema:(json {|{"type":"object"}|}) ~handler () in
  let p = make_dispatch ~tools:[tool] () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"spammer"}}|} in
  List.iter (fun j ->
    match j with `Assoc fields ->
      (match List.assoc_opt "method" fields with
       | Some (`String "notifications/message") -> incr log_count
       | _ -> ())
    | _ -> ()
  ) !notifications;
  Alcotest.(check bool) "logs capped" true (!log_count > 0 && !log_count < 100)

let test_progress_rate_limit () =
  let progress_count = ref 0 in
  let handler (ctx : Context.t) _args =
    for i = 1 to 100 do
      Context.report_progress ctx ~progress:(Float.of_int i /. 100.0) ()
    done;
    Ok [Content.text "ok"] in
  let tool = Tool_def.make ~name:"progspam" ~schema:(json {|{"type":"object"}|}) ~handler () in
  let p = make_dispatch ~tools:[tool] () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"progspam","_meta":{"progressToken":1}}}|} in
  List.iter (fun j ->
    match j with `Assoc fields ->
      (match List.assoc_opt "method" fields with
       | Some (`String "notifications/progress") -> incr progress_count
       | _ -> ())
    | _ -> ()
  ) !notifications;
  Alcotest.(check bool) "progress capped" true (!progress_count > 0 && !progress_count < 100)

let test_below_limit () =
  let p = make_dispatch () in
  init_sequence p;
  let error_count = ref 0 in
  for i = 1 to 3 do
    let msg = Printf.sprintf {|{"jsonrpc":"2.0","id":%d,"method":"tools/call","params":{"name":"echo","arguments":{"text":"x"}}}|} (100 + i) in
    let r = send p msg in
    if is_error_response r then incr error_count
  done;
  Alcotest.(check int) "no rejections below limit" 0 !error_count

let tests = [
  ("rate limiting", [
    Alcotest.test_case "tool rate limit" `Quick test_tool_rate_limit;
    Alcotest.test_case "log rate limit" `Quick test_log_rate_limit;
    Alcotest.test_case "progress rate limit" `Quick test_progress_rate_limit;
    Alcotest.test_case "below limit" `Quick test_below_limit;
  ]);
]
