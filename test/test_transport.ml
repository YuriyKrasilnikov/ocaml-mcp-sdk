(* Behavioral tests for mcp-transport: ndjson, stdio *)

open Mcp_transport

(* ══════════════════════════════════════════════════════════════ *)
(* Ndjson                                                        *)
(* ══════════════════════════════════════════════════════════════ *)

(* Happy path *)
let test_ndjson_roundtrip () =
  let json = `Assoc [("method", `String "ping")] in
  let encoded = Ndjson.encode json in
  match Ndjson.decode encoded with
  | Some json' -> Alcotest.(check string) "same" (Yojson.Safe.to_string json) (Yojson.Safe.to_string json')
  | None -> Alcotest.fail "expected decode"

let test_ndjson_ends_with_newline () =
  let encoded = Ndjson.encode (`Assoc []) in
  let len = String.length encoded in
  Alcotest.(check bool) "newline" true (len > 0 && encoded.[len - 1] = '\n')

let test_ndjson_single_line () =
  let encoded = Ndjson.encode (`Assoc [("a", `Int 1); ("b", `Int 2)]) in
  let lines = String.split_on_char '\n' encoded |> List.filter (fun s -> s <> "") in
  Alcotest.(check int) "one line" 1 (List.length lines)

(* Boundary *)
let test_ndjson_empty_object () =
  match Ndjson.decode (Ndjson.encode (`Assoc [])) with
  | Some (`Assoc []) -> ()
  | _ -> Alcotest.fail "expected empty object"

(* Negative *)
let test_ndjson_invalid_json () =
  Alcotest.(check bool) "none" true (Option.is_none (Ndjson.decode "not json"))

let test_ndjson_empty_string () =
  Alcotest.(check bool) "none" true (Option.is_none (Ndjson.decode ""))

(* Boundary: strips trailing newline *)
let test_ndjson_strips_newline () =
  match Ndjson.decode "{\"x\":1}\n" with
  | Some _ -> () | None -> Alcotest.fail "should strip newline"

let test_ndjson_strips_crlf () =
  match Ndjson.decode "{\"x\":1}\r\n" with
  | Some _ -> () | None -> Alcotest.fail "should strip crlf"

(* Idempotency *)
let test_ndjson_idempotent () =
  let json = `Assoc [("key", `String "val")] in
  let e1 = Ndjson.encode json in
  let e2 = Ndjson.encode json in
  Alcotest.(check string) "same" e1 e2

(* Combinatorial: encode then decode chain *)
let test_ndjson_chain () =
  let json = `Assoc [("id", `Int 42); ("method", `String "tools/list")] in
  match Ndjson.decode (Ndjson.encode json) with
  | Some j -> Alcotest.(check string) "chain" (Yojson.Safe.to_string json) (Yojson.Safe.to_string j)
  | None -> Alcotest.fail "decode"

(* ══════════════════════════════════════════════════════════════ *)
(* Transport.S via Stdio                                         *)
(* ══════════════════════════════════════════════════════════════ *)

(* Happy path: send then recv through pipes *)
let test_stdio_send_recv () =
  let rd, wr = Unix.pipe () in
  let ic = Unix.in_channel_of_descr rd in
  let oc = Unix.out_channel_of_descr wr in
  let t = Stdio.create ~ic ~oc in
  let json = `Assoc [("jsonrpc", `String "2.0"); ("id", `Int 1)] in
  (match Stdio.send t json with Ok () -> () | Error e -> Alcotest.fail e);
  (match Stdio.recv t with
   | Transport.Message j ->
     Alcotest.(check string) "same" (Yojson.Safe.to_string json) (Yojson.Safe.to_string j)
   | _ -> Alcotest.fail "expected Message");
  Stdio.close t

(* Happy path: multiple messages *)
let test_stdio_multiple () =
  let rd, wr = Unix.pipe () in
  let ic = Unix.in_channel_of_descr rd in
  let oc = Unix.out_channel_of_descr wr in
  let t = Stdio.create ~ic ~oc in
  let j1 = `Assoc [("id", `Int 1)] in
  let j2 = `Assoc [("id", `Int 2)] in
  ignore (Stdio.send t j1);
  ignore (Stdio.send t j2);
  (match Stdio.recv t with Transport.Message _ -> () | _ -> Alcotest.fail "first");
  (match Stdio.recv t with Transport.Message _ -> () | _ -> Alcotest.fail "second");
  Stdio.close t

(* Boundary: recv on closed pipe → Closed *)
let test_stdio_recv_closed () =
  let rd, wr = Unix.pipe () in
  let ic = Unix.in_channel_of_descr rd in
  let oc = Unix.out_channel_of_descr wr in
  let t = Stdio.create ~ic ~oc in
  Unix.close wr;
  (match Stdio.recv t with Transport.Closed -> () | _ -> Alcotest.fail "expected Closed")

(* Invariant: NDJSON format on wire *)
let test_stdio_ndjson_format () =
  let rd, wr = Unix.pipe () in
  let ic = Unix.in_channel_of_descr rd in
  let oc = Unix.out_channel_of_descr wr in
  let t = Stdio.create ~ic ~oc in
  ignore (Stdio.send t (`Assoc [("x", `Int 1)]));
  let raw = input_line ic in
  match Yojson.Safe.from_string raw with
  | `Assoc [("x", `Int 1)] -> ()
  | _ -> Alcotest.fail "expected valid json line"

(* Negative: recv invalid JSON → Parse_error *)
let test_stdio_parse_error () =
  let rd, wr = Unix.pipe () in
  let ic = Unix.in_channel_of_descr rd in
  let oc_raw = Unix.out_channel_of_descr wr in
  output_string oc_raw "not json\n";
  flush oc_raw;
  Unix.close wr;
  let oc_dummy = Unix.out_channel_of_descr (Unix.openfile "/dev/null" [Unix.O_WRONLY] 0) in
  let t = Stdio.create ~ic ~oc:oc_dummy in
  (match Stdio.recv t with
   | Transport.Parse_error _ -> ()
   | _ -> Alcotest.fail "expected Parse_error")

(* Invariant: Parse_error vs Closed are distinct *)
let test_stdio_parse_vs_closed () =
  let rd, wr = Unix.pipe () in
  let ic = Unix.in_channel_of_descr rd in
  let oc_raw = Unix.out_channel_of_descr wr in
  output_string oc_raw "bad json\n";
  flush oc_raw;
  Unix.close wr;
  let oc_dummy = Unix.out_channel_of_descr (Unix.openfile "/dev/null" [Unix.O_WRONLY] 0) in
  let t = Stdio.create ~ic ~oc:oc_dummy in
  (match Stdio.recv t with Transport.Parse_error _ -> () | _ -> Alcotest.fail "first: parse_error");
  (match Stdio.recv t with Transport.Closed -> () | _ -> Alcotest.fail "second: closed")

(* Negative: send to closed pipe → Error *)
let test_stdio_send_closed () =
  let rd, wr = Unix.pipe () in
  Unix.close rd;
  let oc = Unix.out_channel_of_descr wr in
  let ic_dummy = Unix.in_channel_of_descr (Unix.openfile "/dev/null" [Unix.O_RDONLY] 0) in
  let t = Stdio.create ~ic:ic_dummy ~oc in
  (match Stdio.send t (`Assoc []) with
   | Error _ -> ()
   | Ok () -> Alcotest.fail "expected Error")

(* Idempotency: send same message twice *)
let test_stdio_idempotent () =
  let rd, wr = Unix.pipe () in
  let ic = Unix.in_channel_of_descr rd in
  let oc = Unix.out_channel_of_descr wr in
  let t = Stdio.create ~ic ~oc in
  let json = `Assoc [("x", `Int 1)] in
  ignore (Stdio.send t json);
  ignore (Stdio.send t json);
  let r1 = Stdio.recv t in
  let r2 = Stdio.recv t in
  (match r1, r2 with
   | Transport.Message j1, Transport.Message j2 ->
     Alcotest.(check string) "same"
       (Yojson.Safe.to_string j1) (Yojson.Safe.to_string j2)
   | _ -> Alcotest.fail "both messages");
  Stdio.close t

(* Combinatorial: send, close, recv *)
let test_stdio_send_close_recv () =
  let rd, wr = Unix.pipe () in
  let ic = Unix.in_channel_of_descr rd in
  let oc = Unix.out_channel_of_descr wr in
  let t = Stdio.create ~ic ~oc in
  ignore (Stdio.send t (`Assoc [("id", `Int 1)]));
  Stdio.close t;
  (match Stdio.recv t with Transport.Message _ -> () | _ -> Alcotest.fail "should get buffered message");
  (match Stdio.recv t with Transport.Closed -> () | _ -> Alcotest.fail "then closed")

(* ══════════════════════════════════════════════════════════════ *)
(* Runner                                                        *)
(* ══════════════════════════════════════════════════════════════ *)

let () = Sys.set_signal Sys.sigpipe Sys.Signal_ignore
let () =
  Alcotest.run "mcp-transport" [
    "ndjson", [
      Alcotest.test_case "roundtrip" `Quick test_ndjson_roundtrip;
      Alcotest.test_case "ends with newline" `Quick test_ndjson_ends_with_newline;
      Alcotest.test_case "single line" `Quick test_ndjson_single_line;
      Alcotest.test_case "empty object" `Quick test_ndjson_empty_object;
      Alcotest.test_case "invalid json" `Quick test_ndjson_invalid_json;
      Alcotest.test_case "empty string" `Quick test_ndjson_empty_string;
      Alcotest.test_case "strips newline" `Quick test_ndjson_strips_newline;
      Alcotest.test_case "strips crlf" `Quick test_ndjson_strips_crlf;
      Alcotest.test_case "idempotent" `Quick test_ndjson_idempotent;
      Alcotest.test_case "chain" `Quick test_ndjson_chain;
    ];
    "stdio", [
      Alcotest.test_case "send recv" `Quick test_stdio_send_recv;
      Alcotest.test_case "multiple" `Quick test_stdio_multiple;
      Alcotest.test_case "recv closed" `Quick test_stdio_recv_closed;
      Alcotest.test_case "ndjson format" `Quick test_stdio_ndjson_format;
      Alcotest.test_case "parse error" `Quick test_stdio_parse_error;
      Alcotest.test_case "parse vs closed" `Quick test_stdio_parse_vs_closed;
      Alcotest.test_case "send closed" `Quick test_stdio_send_closed;
      Alcotest.test_case "idempotent" `Quick test_stdio_idempotent;
      Alcotest.test_case "send close recv" `Quick test_stdio_send_close_recv;
    ];
  ]
