open Mcp_protocol

let json = Helpers.json

let test_roundtrip () =
  let e = Error.make ~code:(-32601) ~message:"Method not found" () in
  let e' = Error.t_of_yojson (Error.yojson_of_t e) in
  Alcotest.(check int) "code" e.code e'.code;
  Alcotest.(check string) "msg" e.message e'.message

let test_with_data () =
  let data = `Assoc [("detail", `String "x")] in
  let e = Error.make ~code:(-32602) ~message:"Invalid" ~data () in
  let e' = Error.t_of_yojson (Error.yojson_of_t e) in
  Alcotest.(check bool) "has data" true (Option.is_some e'.data)

let test_reject_invalid () =
  match Error.t_of_yojson (`String "nope") with exception _ -> () | _ -> Alcotest.fail "reject"

let test_empty_message () =
  let e = Error.make ~code:0 ~message:"" () in
  let e' = Error.t_of_yojson (Error.yojson_of_t e) in
  Alcotest.(check string) "empty" "" e'.message

let test_standard_codes () =
  let codes = [
    Error.parse_error "x";
    Error.invalid_request "x";
    Error.method_not_found "x";
    Error.invalid_params "x";
    Error.internal_error "x";
  ] in
  let expected = [-32700; -32600; -32601; -32602; -32603] in
  List.iter2 (fun e c ->
    Alcotest.(check int) "code" c e.Error.code
  ) codes expected

let test_missing_code () =
  let j = json {|{"message":"bad"}|} in
  match Error.t_of_yojson j with exception _ -> () | _ -> Alcotest.fail "reject missing code"

let test_missing_message () =
  let j = json {|{"code":-32600}|} in
  match Error.t_of_yojson j with exception _ -> () | _ -> Alcotest.fail "reject missing message"

let tests = [
  ("error", [
    Alcotest.test_case "roundtrip" `Quick test_roundtrip;
    Alcotest.test_case "with data" `Quick test_with_data;
    Alcotest.test_case "reject invalid" `Quick test_reject_invalid;
    Alcotest.test_case "empty message" `Quick test_empty_message;
    Alcotest.test_case "standard codes" `Quick test_standard_codes;
    Alcotest.test_case "missing code" `Quick test_missing_code;
    Alcotest.test_case "missing message" `Quick test_missing_message;
  ]);
]
