open Mcp_protocol
open Mcp_server_eio
open Helpers

let test_after_modifies () =
  let hooks = { Server.default_hooks with
    after_tool_call = (fun _ctx result ->
      { result with Call_tool_result.content = [Content.text "modified"] }) } in
  let p = make_dispatch ~hooks () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"original"}}}|} in
  match get_result_field "content" r with
  | Some (`List [(`Assoc fields)]) ->
    (match List.assoc_opt "text" fields with
     | Some (`String "modified") -> ()
     | _ -> Alcotest.fail "expected modified")
  | _ -> Alcotest.fail "expected content"

let test_default_passthrough () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"echo","arguments":{"text":"hello"}}}|} in
  match get_result_field "content" r with
  | Some (`List [(`Assoc fields)]) ->
    (match List.assoc_opt "text" fields with
     | Some (`String "hello") -> ()
     | _ -> Alcotest.fail "expected hello")
  | _ -> Alcotest.fail "expected content"

let test_completion_access () =
  let hooks = { Server.default_hooks with
    before_tool_call = (fun _ctx _name _args -> Ok ()) } in
  let completion _ctx _ref _arg =
    { Completion_result.values = ["secret"]; total = None; has_more = None } in
  let p = make_dispatch ~hooks ~completion () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"completion/complete","params":{"ref":{"type":"ref/prompt","name":"x"},"argument":{"name":"a","value":"b"}}}|} in
  Alcotest.(check bool) "not error" false (is_error_response r)

let tests = [
  ("hooks", [
    Alcotest.test_case "after modifies" `Quick test_after_modifies;
    Alcotest.test_case "default passthrough" `Quick test_default_passthrough;
    Alcotest.test_case "completion access" `Quick test_completion_access;
  ]);
]
