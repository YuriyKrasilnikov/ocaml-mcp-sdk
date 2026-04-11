open Mcp_protocol

let test_int_roundtrip () =
  let id = Id.Int 42 in
  Alcotest.(check bool) "int" true (Id.t_of_yojson (Id.yojson_of_t id) = id)

let test_string_roundtrip () =
  let id = Id.String "abc-123" in
  Alcotest.(check bool) "string" true (Id.t_of_yojson (Id.yojson_of_t id) = id)

let test_reject_bool () =
  match Id.t_of_yojson (`Bool true) with exception _ -> () | _ -> Alcotest.fail "reject bool"

let test_reject_float () =
  match Id.t_of_yojson (`Float 1.5) with exception _ -> () | _ -> Alcotest.fail "reject float"

let test_reject_array () =
  match Id.t_of_yojson (`List []) with exception _ -> () | _ -> Alcotest.fail "reject array"

let test_reject_null () =
  match Id.t_of_yojson `Null with exception _ -> () | _ -> Alcotest.fail "reject null"

let test_zero () =
  Alcotest.(check bool) "zero" true (Id.t_of_yojson (`Int 0) = Id.Int 0)

let test_negative () =
  Alcotest.(check bool) "neg" true (Id.t_of_yojson (`Int (-1)) = Id.Int (-1))

let test_empty_string () =
  Alcotest.(check bool) "empty" true (Id.t_of_yojson (`String "") = Id.String "")

let test_encode_null () =
  match Id.encode_null_id () with `Null -> () | _ -> Alcotest.fail "expected null json"

let test_idempotent () =
  let id = Id.Int 99 in
  let j1 = Id.yojson_of_t id |> Yojson.Safe.to_string in
  let j2 = Id.yojson_of_t id |> Yojson.Safe.to_string in
  Alcotest.(check string) "same" j1 j2

let tests = [
  ("id", [
    Alcotest.test_case "int roundtrip" `Quick test_int_roundtrip;
    Alcotest.test_case "string roundtrip" `Quick test_string_roundtrip;
    Alcotest.test_case "reject bool" `Quick test_reject_bool;
    Alcotest.test_case "reject float" `Quick test_reject_float;
    Alcotest.test_case "reject array" `Quick test_reject_array;
    Alcotest.test_case "reject null" `Quick test_reject_null;
    Alcotest.test_case "zero" `Quick test_zero;
    Alcotest.test_case "negative" `Quick test_negative;
    Alcotest.test_case "empty string" `Quick test_empty_string;
    Alcotest.test_case "encode null" `Quick test_encode_null;
    Alcotest.test_case "idempotent" `Quick test_idempotent;
  ]);
]
