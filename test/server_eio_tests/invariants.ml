open Mcp_protocol
open Mcp_server_eio
open Helpers

let test_response_id_matches () =
  let p = make_dispatch () in
  init_sequence p;
  List.iter (fun id ->
    let msg = Printf.sprintf {|{"jsonrpc":"2.0","id":%d,"method":"ping"}|} id in
    let r = send p msg in
    Alcotest.(check (option int)) (Printf.sprintf "id %d" id) (Some id)
      (match get_response_id r with Some (Id.Int i) -> Some i | _ -> None)
  ) [100; 101; 102]

let test_batch_response_count () =
  let p = make_dispatch () in
  init_sequence p;
  let batch = json {|[{"jsonrpc":"2.0","id":1,"method":"ping"},{"jsonrpc":"2.0","id":2,"method":"ping"},{"jsonrpc":"2.0","method":"notifications/roots/list_changed"}]|} in
  let r = send_json p batch in
  match r with
  | Some (`List responses) ->
    Alcotest.(check int) "2 responses for 2 requests" 2 (List.length responses)
  | _ -> Alcotest.fail "expected batch"

let test_notification_no_response () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","method":"notifications/roots/list_changed"}|} in
  Alcotest.(check bool) "no response" true (r = None)

let test_validation_fail_is_jsonrpc_error () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":123}}}|} in
  match r with
  | Some (`Assoc fields) ->
    Alcotest.(check bool) "has error field" true (List.mem_assoc "error" fields);
    Alcotest.(check bool) "no result field" false (List.mem_assoc "result" fields)
  | _ -> Alcotest.fail "no response"

let test_capabilities_stable () =
  let p = make_dispatch () in
  let r1 = send p {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|} in
  let _ = send p {|{"jsonrpc":"2.0","method":"notifications/initialized"}|} in
  let caps1 = get_result_field "capabilities" r1 in
  let _ = send p {|{"jsonrpc":"2.0","id":2,"method":"ping"}|} in
  let _ = send p {|{"jsonrpc":"2.0","id":3,"method":"tools/list"}|} in
  let _ = send p {|{"jsonrpc":"2.0","id":4,"method":"tools/call","params":{"name":"echo","arguments":{"text":"hi"}}}|} in
  let caps1_json = match caps1 with Some j -> Yojson.Safe.to_string j | None -> "" in
  let server_caps = Server.capabilities p.server in
  let caps2_json = Yojson.Safe.to_string (Capabilities.yojson_of_t server_caps) in
  Alcotest.(check string) "capabilities unchanged" caps1_json caps2_json

let tests = [
  ("invariants", [
    Alcotest.test_case "response id matches" `Quick test_response_id_matches;
    Alcotest.test_case "batch count" `Quick test_batch_response_count;
    Alcotest.test_case "notification no response" `Quick test_notification_no_response;
    Alcotest.test_case "validation is jsonrpc error" `Quick test_validation_fail_is_jsonrpc_error;
    Alcotest.test_case "capabilities stable" `Quick test_capabilities_stable;
  ]);
]
