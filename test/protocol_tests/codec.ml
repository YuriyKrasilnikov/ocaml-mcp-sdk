open Mcp_protocol

let json = Helpers.json

(* ── Happy path ──────────────────────────────────────────────── *)

let test_decode_single_request () =
  let j = json {|{"jsonrpc":"2.0","id":1,"method":"ping"}|} in
  match Codec.decode j with
  | Ok (Message.Request (Id.Int 1, Message.Ping)) -> ()
  | Ok _ -> Alcotest.fail "wrong decode"
  | Error e -> Alcotest.fail e

let test_decode_single_notification () =
  let j = json {|{"jsonrpc":"2.0","method":"notifications/initialized"}|} in
  match Codec.decode j with
  | Ok (Message.Notification Message.Initialized) -> ()
  | Ok _ -> Alcotest.fail "wrong decode"
  | Error e -> Alcotest.fail e

let test_decode_response_result () =
  let j = json {|{"jsonrpc":"2.0","id":1,"result":{"key":"val"}}|} in
  match Codec.decode j with
  | Ok (Message.Response (Id.Int 1, _)) -> ()
  | Ok _ -> Alcotest.fail "wrong decode"
  | Error e -> Alcotest.fail e

let test_decode_response_error () =
  let j = json {|{"jsonrpc":"2.0","id":1,"error":{"code":-32600,"message":"bad"}}|} in
  match Codec.decode j with
  | Ok (Message.Response (Id.Int 1, _)) -> ()
  | Ok _ -> Alcotest.fail "wrong decode"
  | Error e -> Alcotest.fail e

let test_decode_batch_requests () =
  let j = json {|[{"jsonrpc":"2.0","id":1,"method":"ping"},{"jsonrpc":"2.0","id":2,"method":"ping"}]|} in
  match Codec.decode j with
  | Ok (Message.Batch [Message.Request (Id.Int 1, Message.Ping);
                      Message.Request (Id.Int 2, Message.Ping)]) -> ()
  | Ok _ -> Alcotest.fail "wrong batch decode"
  | Error e -> Alcotest.fail e

let test_decode_batch_mixed () =
  let j = json {|[{"jsonrpc":"2.0","id":1,"method":"ping"},{"jsonrpc":"2.0","method":"notifications/initialized"}]|} in
  match Codec.decode j with
  | Ok (Message.Batch [Message.Request (Id.Int 1, Message.Ping);
                      Message.Notification Message.Initialized]) -> ()
  | Ok _ -> Alcotest.fail "wrong batch decode"
  | Error e -> Alcotest.fail e

let test_encode_result () =
  let j = Codec.encode_result (Id.Int 1) (`Assoc [("x", `Int 42)]) in
  match j with
  | `Assoc fields ->
    Alcotest.(check string) "jsonrpc" "2.0"
      (match List.assoc "jsonrpc" fields with `String s -> s | _ -> "");
    Alcotest.(check bool) "has id" true (List.mem_assoc "id" fields);
    Alcotest.(check bool) "has result" true (List.mem_assoc "result" fields)
  | _ -> Alcotest.fail "not object"

let test_encode_error () =
  let e = Error.make ~code:(-32601) ~message:"not found" () in
  let j = Codec.encode_error (Id.Int 1) e in
  match j with
  | `Assoc fields ->
    Alcotest.(check bool) "has error" true (List.mem_assoc "error" fields);
    Alcotest.(check bool) "no result" false (List.mem_assoc "result" fields)
  | _ -> Alcotest.fail "not object"

let test_encode_batch () =
  let r1 = Codec.encode_result (Id.Int 1) (`Assoc []) in
  let r2 = Codec.encode_result (Id.Int 2) (`Assoc []) in
  match Codec.encode_batch [r1; r2] with
  | `List [_; _] -> ()
  | _ -> Alcotest.fail "expected list of 2"

let test_roundtrip () =
  let j = Codec.encode_result (Id.Int 5) (`Assoc [("v", `Bool true)]) in
  match Codec.decode j with
  | Ok (Message.Response (Id.Int 5, _)) -> ()
  | _ -> Alcotest.fail "roundtrip failed"

let test_encode_error_no_id () =
  let e = Error.make ~code:(-32700) ~message:"parse" () in
  let j = Codec.encode_error_no_id e in
  match j with
  | `Assoc fields ->
    (match List.assoc "id" fields with `Null -> () | _ -> Alcotest.fail "id should be null");
    Alcotest.(check bool) "has error" true (List.mem_assoc "error" fields)
  | _ -> Alcotest.fail "not object"

let test_encode_request () =
  let j = Codec.encode_request (Id.Int 1) "sampling/createMessage" (`Assoc [("maxTokens", `Int 100)]) in
  match j with
  | `Assoc fields ->
    Alcotest.(check string) "method" "sampling/createMessage"
      (match List.assoc "method" fields with `String s -> s | _ -> "");
    Alcotest.(check bool) "has params" true (List.mem_assoc "params" fields)
  | _ -> Alcotest.fail "not object"

let test_encode_notification_with_params () =
  let j = Codec.encode_notification "notifications/message"
    (Some (`Assoc [("level", `String "info"); ("data", `String "hi")])) in
  match j with
  | `Assoc fields ->
    Alcotest.(check bool) "has params" true (List.mem_assoc "params" fields)
  | _ -> Alcotest.fail "not object"

let test_encode_notification_no_params () =
  let j = Codec.encode_notification "notifications/resources/list_changed" None in
  match j with
  | `Assoc fields ->
    Alcotest.(check bool) "no params" false (List.mem_assoc "params" fields);
    Alcotest.(check bool) "no id" false (List.mem_assoc "id" fields)
  | _ -> Alcotest.fail "not object"

(* ── Negative ────────────────────────────────────────────────── *)

let test_reject_null_id () =
  let j = json {|{"jsonrpc":"2.0","id":null,"method":"ping"}|} in
  Alcotest.(check bool) "null id rejected" true (Helpers.is_error (Codec.decode j))

let test_reject_init_in_batch () =
  let j = json {|[{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}]|} in
  Alcotest.(check bool) "init in batch rejected" true (Helpers.is_error (Codec.decode j))

let test_reject_no_jsonrpc () =
  let j = json {|{"id":1,"method":"ping"}|} in
  Alcotest.(check bool) "no jsonrpc rejected" true (Helpers.is_error (Codec.decode j))

let test_reject_no_method () =
  let j = json {|{"jsonrpc":"2.0","id":1}|} in
  match Codec.decode j with
  | Ok (Message.Response _) -> ()
  | Error _ -> ()
  | _ -> Alcotest.fail "should be response or error"

let test_reject_empty_batch () =
  let j = json {|[]|} in
  Alcotest.(check bool) "empty batch rejected" true (Helpers.is_error (Codec.decode j))

let test_reject_non_json () =
  match Codec.decode (`String "not json-rpc") with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "should reject non-object"

(* ── Boundary ────────────────────────────────────────────────── *)

let test_batch_single_element () =
  let j = json {|[{"jsonrpc":"2.0","id":1,"method":"ping"}]|} in
  match Codec.decode j with
  | Ok (Message.Batch [Message.Request (Id.Int 1, Message.Ping)]) -> ()
  | Ok _ -> Alcotest.fail "wrong single-element batch"
  | Error e -> Alcotest.fail e

let test_id_zero () =
  let j = json {|{"jsonrpc":"2.0","id":0,"method":"ping"}|} in
  match Codec.decode j with
  | Ok (Message.Request (Id.Int 0, Message.Ping)) -> ()
  | _ -> Alcotest.fail "id 0 should work"

let test_long_string_id () =
  let long_id = String.make 1000 'x' in
  let j = json (Printf.sprintf {|{"jsonrpc":"2.0","id":"%s","method":"ping"}|} long_id) in
  match Codec.decode j with
  | Ok (Message.Request (Id.String s, Message.Ping)) ->
    Alcotest.(check int) "long id" 1000 (String.length s)
  | _ -> Alcotest.fail "long string id should work"

let test_unknown_request_method () =
  let j = json {|{"jsonrpc":"2.0","id":1,"method":"custom/foo"}|} in
  Helpers.check_request_method "unknown method" "custom/foo" (Codec.decode j)

let test_unknown_notification () =
  let j = json {|{"jsonrpc":"2.0","method":"notifications/custom"}|} in
  match Codec.decode j with
  | Ok (Message.Notification (Message.Unknown_notification "notifications/custom")) -> ()
  | Ok _ -> Alcotest.fail "wrong unknown notification"
  | Error e -> Alcotest.fail e

let test_extra_fields () =
  let j = json {|{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"echo","extra_field":"ignored"}}|} in
  match Codec.decode j with
  | Ok (Message.Request (_, Message.Tools_call { name; _ })) ->
    Alcotest.(check string) "name" "echo" name
  | _ -> Alcotest.fail "should accept extra fields"

let test_encode_batch_empty () =
  match Codec.encode_batch [] with
  | `List [] -> ()
  | _ -> Alcotest.fail "empty batch should produce empty list"

(* ── Invariants ──────────────────────────────────────────────── *)

let spec_request_methods = [
  ("initialize", {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|}, "initialize");
  ("ping", {|{"jsonrpc":"2.0","id":2,"method":"ping"}|}, "ping");
  ("tools/list", {|{"jsonrpc":"2.0","id":3,"method":"tools/list"}|}, "tools/list");
  ("tools/call", {|{"jsonrpc":"2.0","id":4,"method":"tools/call","params":{"name":"echo"}}|}, "tools/call");
  ("resources/list", {|{"jsonrpc":"2.0","id":5,"method":"resources/list"}|}, "resources/list");
  ("resources/read", {|{"jsonrpc":"2.0","id":6,"method":"resources/read","params":{"uri":"file:///x"}}|}, "resources/read");
  ("resources/templates/list", {|{"jsonrpc":"2.0","id":7,"method":"resources/templates/list"}|}, "resources/templates/list");
  ("resources/subscribe", {|{"jsonrpc":"2.0","id":8,"method":"resources/subscribe","params":{"uri":"file:///x"}}|}, "resources/subscribe");
  ("resources/unsubscribe", {|{"jsonrpc":"2.0","id":9,"method":"resources/unsubscribe","params":{"uri":"file:///x"}}|}, "resources/unsubscribe");
  ("prompts/list", {|{"jsonrpc":"2.0","id":10,"method":"prompts/list"}|}, "prompts/list");
  ("prompts/get", {|{"jsonrpc":"2.0","id":11,"method":"prompts/get","params":{"name":"greet"}}|}, "prompts/get");
  ("completion/complete", {|{"jsonrpc":"2.0","id":12,"method":"completion/complete","params":{"ref":{"type":"ref/prompt","name":"x"},"argument":{"name":"a","value":"b"}}}|}, "completion/complete");
  ("logging/setLevel", {|{"jsonrpc":"2.0","id":13,"method":"logging/setLevel","params":{"level":"info"}}|}, "logging/setLevel");
]

let test_all_request_methods () =
  List.iter (fun (label, json_str, expected) ->
    Helpers.check_request_method label expected (Codec.decode (json json_str))
  ) spec_request_methods

let spec_notifications = [
  ("initialized", {|{"jsonrpc":"2.0","method":"notifications/initialized"}|});
  ("cancelled", {|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":1}}|});
  ("progress", {|{"jsonrpc":"2.0","method":"notifications/progress","params":{"progressToken":1,"progress":0.5}}|});
  ("roots/list_changed", {|{"jsonrpc":"2.0","method":"notifications/roots/list_changed"}|});
]

let test_all_notifications () =
  List.iter (fun (label, json_str) ->
    match Codec.decode (json json_str) with
    | Ok (Message.Notification _) -> ()
    | Ok _ -> Alcotest.fail (label ^ ": not a notification")
    | Error e -> Alcotest.fail (label ^ ": " ^ e)
  ) spec_notifications

(* ── Equivalence ─────────────────────────────────────────────── *)

let test_id_int_vs_string () =
  let j_int = json {|{"jsonrpc":"2.0","id":1,"method":"ping"}|} in
  let j_str = json {|{"jsonrpc":"2.0","id":"1","method":"ping"}|} in
  (match Codec.decode j_int with
   | Ok (Message.Request (Id.Int 1, _)) -> ()
   | _ -> Alcotest.fail "int id");
  (match Codec.decode j_str with
   | Ok (Message.Request (Id.String "1", _)) -> ()
   | _ -> Alcotest.fail "string id")

(* ── Combinatorial ───────────────────────────────────────────── *)

let test_batch_roundtrip () =
  let r1 = Codec.encode_result (Id.Int 1) (`Assoc [("a", `Int 1)]) in
  let r2 = Codec.encode_result (Id.Int 2) (`Assoc [("b", `Int 2)]) in
  let batch_json = Codec.encode_batch [r1; r2] in
  match Codec.decode batch_json with
  | Ok (Message.Batch [Message.Response (Id.Int 1, _); Message.Response (Id.Int 2, _)]) -> ()
  | Ok _ -> Alcotest.fail "wrong batch roundtrip"
  | Error e -> Alcotest.fail e

(* ── Idempotency ─────────────────────────────────────────────── *)

let test_decode_idempotent () =
  let j = json {|{"jsonrpc":"2.0","id":1,"method":"ping"}|} in
  let r1 = Codec.decode j in
  let r2 = Codec.decode j in
  match r1, r2 with
  | Ok (Message.Request (Id.Int 1, Message.Ping)),
    Ok (Message.Request (Id.Int 1, Message.Ping)) -> ()
  | _ -> Alcotest.fail "decode not idempotent"

let test_request_vs_notification () =
  let req = json {|{"jsonrpc":"2.0","id":1,"method":"ping"}|} in
  let notif = json {|{"jsonrpc":"2.0","method":"notifications/initialized"}|} in
  (match Codec.decode req with
   | Ok (Message.Request _) -> ()
   | _ -> Alcotest.fail "expected request");
  (match Codec.decode notif with
   | Ok (Message.Notification _) -> ()
   | _ -> Alcotest.fail "expected notification")

let test_encode_decode_reencode () =
  let original = Codec.encode_result (Id.Int 7) (`Assoc [("key", `String "val")]) in
  let s1 = Yojson.Safe.to_string original in
  match Codec.decode original with
  | Ok (Message.Response (Id.Int 7, result)) ->
    let reencoded = Codec.encode_result (Id.Int 7) result in
    let s2 = Yojson.Safe.to_string reencoded in
    Alcotest.(check string) "re-encoded matches" s1 s2
  | _ -> Alcotest.fail "decode failed"

let test_error_then_result () =
  let e = Error.make ~code:(-32601) ~message:"not found" () in
  let err_json = Codec.encode_error (Id.Int 1) e in
  let res_json = Codec.encode_result (Id.Int 2) (`Assoc [("ok", `Bool true)]) in
  (match Codec.decode err_json with
   | Ok (Message.Response (Id.Int 1, _)) -> ()
   | _ -> Alcotest.fail "error decode failed");
  (match Codec.decode res_json with
   | Ok (Message.Response (Id.Int 2, _)) -> ()
   | _ -> Alcotest.fail "result decode failed")

let test_encode_result_idempotent () =
  let j1 = Codec.encode_result (Id.Int 1) (`Assoc [("x", `Int 1)]) in
  let j2 = Codec.encode_result (Id.Int 1) (`Assoc [("x", `Int 1)]) in
  Alcotest.(check string) "same" (Yojson.Safe.to_string j1) (Yojson.Safe.to_string j2)

let test_encode_error_idempotent () =
  let e = Error.make ~code:(-32600) ~message:"bad" () in
  let j1 = Codec.encode_error (Id.Int 1) e in
  let j2 = Codec.encode_error (Id.Int 1) e in
  Alcotest.(check string) "same" (Yojson.Safe.to_string j1) (Yojson.Safe.to_string j2)

let tests = [
  ("codec happy", [
    Alcotest.test_case "decode single request" `Quick test_decode_single_request;
    Alcotest.test_case "decode single notification" `Quick test_decode_single_notification;
    Alcotest.test_case "decode response result" `Quick test_decode_response_result;
    Alcotest.test_case "decode response error" `Quick test_decode_response_error;
    Alcotest.test_case "decode batch requests" `Quick test_decode_batch_requests;
    Alcotest.test_case "decode batch mixed" `Quick test_decode_batch_mixed;
    Alcotest.test_case "encode result" `Quick test_encode_result;
    Alcotest.test_case "encode error" `Quick test_encode_error;
    Alcotest.test_case "encode batch" `Quick test_encode_batch;
    Alcotest.test_case "roundtrip" `Quick test_roundtrip;
    Alcotest.test_case "encode error no id" `Quick test_encode_error_no_id;
    Alcotest.test_case "encode request" `Quick test_encode_request;
    Alcotest.test_case "encode notification with params" `Quick test_encode_notification_with_params;
    Alcotest.test_case "encode notification no params" `Quick test_encode_notification_no_params;
  ]);
  ("codec negative", [
    Alcotest.test_case "reject null id" `Quick test_reject_null_id;
    Alcotest.test_case "reject init in batch" `Quick test_reject_init_in_batch;
    Alcotest.test_case "reject no jsonrpc" `Quick test_reject_no_jsonrpc;
    Alcotest.test_case "reject no method" `Quick test_reject_no_method;
    Alcotest.test_case "reject empty batch" `Quick test_reject_empty_batch;
    Alcotest.test_case "reject non-json" `Quick test_reject_non_json;
  ]);
  ("codec boundary", [
    Alcotest.test_case "batch single element" `Quick test_batch_single_element;
    Alcotest.test_case "id zero" `Quick test_id_zero;
    Alcotest.test_case "long string id" `Quick test_long_string_id;
    Alcotest.test_case "unknown request method" `Quick test_unknown_request_method;
    Alcotest.test_case "unknown notification" `Quick test_unknown_notification;
    Alcotest.test_case "extra fields" `Quick test_extra_fields;
    Alcotest.test_case "encode batch empty" `Quick test_encode_batch_empty;
  ]);
  ("codec invariants", [
    Alcotest.test_case "all request methods" `Quick test_all_request_methods;
    Alcotest.test_case "all notifications" `Quick test_all_notifications;
  ]);
  ("codec equivalence", [
    Alcotest.test_case "id int vs string" `Quick test_id_int_vs_string;
    Alcotest.test_case "request vs notification" `Quick test_request_vs_notification;
  ]);
  ("codec combinatorial", [
    Alcotest.test_case "batch roundtrip" `Quick test_batch_roundtrip;
    Alcotest.test_case "encode decode re-encode" `Quick test_encode_decode_reencode;
    Alcotest.test_case "error then result" `Quick test_error_then_result;
  ]);
  ("codec idempotency", [
    Alcotest.test_case "decode idempotent" `Quick test_decode_idempotent;
    Alcotest.test_case "encode result idempotent" `Quick test_encode_result_idempotent;
    Alcotest.test_case "encode error idempotent" `Quick test_encode_error_idempotent;
  ]);
]
