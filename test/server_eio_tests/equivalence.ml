open Mcp_protocol
open Mcp_server_eio
open Helpers

let test_int_id_preserved () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":42,"method":"ping"}|} in
  Alcotest.(check (option int)) "id" (Some 42)
    (match get_response_id r with Some (Id.Int i) -> Some i | _ -> None)

let test_string_id_preserved () =
  let p = make_dispatch () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":"abc","method":"ping"}|} in
  Alcotest.(check (option string)) "id" (Some "abc")
    (match get_response_id r with Some (Id.String s) -> Some s | _ -> None)

let test_progress_token_int () =
  let handler (ctx : Context.t) _args =
    Context.report_progress ctx ~progress:0.5 ();
    Ok [Content.text "done"] in
  let tool = Tool_def.make ~name:"pt" ~schema:(json {|{"type":"object"}|}) ~handler () in
  let p = make_dispatch ~tools:[tool] () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"pt","_meta":{"progressToken":42}}}|} in
  let has_int_token = List.exists (fun j ->
    match j with `Assoc fields ->
      (match List.assoc_opt "params" fields with
       | Some (`Assoc params) ->
         (match List.assoc_opt "progressToken" params with
          | Some (`Int 42) -> true | _ -> false)
       | _ -> false)
    | _ -> false
  ) !notifications in
  Alcotest.(check bool) "int token" true has_int_token

let test_progress_token_string () =
  let handler (ctx : Context.t) _args =
    Context.report_progress ctx ~progress:0.5 ();
    Ok [Content.text "done"] in
  let tool = Tool_def.make ~name:"pt" ~schema:(json {|{"type":"object"}|}) ~handler () in
  let p = make_dispatch ~tools:[tool] () in
  init_sequence p;
  let _ = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"pt","_meta":{"progressToken":"tok-1"}}}|} in
  let has_string_token = List.exists (fun j ->
    match j with `Assoc fields ->
      (match List.assoc_opt "params" fields with
       | Some (`Assoc params) ->
         (match List.assoc_opt "progressToken" params with
          | Some (`String "tok-1") -> true | _ -> false)
       | _ -> false)
    | _ -> false
  ) !notifications in
  Alcotest.(check bool) "string token" true has_string_token

let test_content_types_in_result () =
  let handler _ctx _args =
    Ok [Content.text "t"; Content.image ~data:"img" ~mime_type:"image/png";
        Content.audio ~data:"au" ~mime_type:"audio/wav"] in
  let tool = Tool_def.make ~name:"multi" ~schema:(json {|{"type":"object"}|}) ~handler () in
  let p = make_dispatch ~tools:[tool] () in
  init_sequence p;
  let r = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"multi"}}|} in
  match get_result_field "content" r with
  | Some (`List items) -> Alcotest.(check int) "3 items" 3 (List.length items)
  | _ -> Alcotest.fail "expected content list"

let test_multiple_tools () =
  let handler_a _ctx _args = Ok [Content.text "A"] in
  let handler_b _ctx _args = Ok [Content.text "B"] in
  let tool_a = Tool_def.make ~name:"a" ~schema:(json {|{"type":"object"}|}) ~handler:handler_a () in
  let tool_b = Tool_def.make ~name:"b" ~schema:(json {|{"type":"object"}|}) ~handler:handler_b () in
  let p = make_dispatch ~tools:[tool_a; tool_b] () in
  init_sequence p;
  let ra = send p {|{"jsonrpc":"2.0","id":10,"method":"tools/call","params":{"name":"a"}}|} in
  let rb = send p {|{"jsonrpc":"2.0","id":11,"method":"tools/call","params":{"name":"b"}}|} in
  let get_text r = match get_result_field "content" r with
    | Some (`List [(`Assoc f)]) -> (match List.assoc_opt "text" f with Some (`String s) -> s | _ -> "") | _ -> "" in
  Alcotest.(check string) "tool a" "A" (get_text ra);
  Alcotest.(check string) "tool b" "B" (get_text rb)

let test_resource_contents_text_vs_blob () =
  let resource_read _ctx uri =
    if String.length uri > 0 && uri.[String.length uri - 1] = 'b' then
      Ok [Resource_contents.blob ~uri ~mime_type:"application/octet-stream" "AQID"]
    else
      Ok [Resource_contents.text ~uri "hello"] in
  let p = make_dispatch ~resource_read () in
  init_sequence p;
  let r_text = send p {|{"jsonrpc":"2.0","id":10,"method":"resources/read","params":{"uri":"file:///x.txt"}}|} in
  let r_blob = send p {|{"jsonrpc":"2.0","id":11,"method":"resources/read","params":{"uri":"file:///x.b"}}|} in
  Alcotest.(check bool) "text ok" false (is_error_response r_text);
  Alcotest.(check bool) "blob ok" false (is_error_response r_blob);
  let has_text_field = match get_result_field "contents" r_text with
    | Some (`List [(`Assoc f)]) -> List.mem_assoc "text" f
    | _ -> false in
  let has_blob_field = match get_result_field "contents" r_blob with
    | Some (`List [(`Assoc f)]) -> List.mem_assoc "blob" f
    | _ -> false in
  Alcotest.(check bool) "text has text" true has_text_field;
  Alcotest.(check bool) "blob has blob" true has_blob_field

let tests = [
  ("equivalence", [
    Alcotest.test_case "int id" `Quick test_int_id_preserved;
    Alcotest.test_case "string id" `Quick test_string_id_preserved;
    Alcotest.test_case "progress token int" `Quick test_progress_token_int;
    Alcotest.test_case "progress token string" `Quick test_progress_token_string;
    Alcotest.test_case "content types" `Quick test_content_types_in_result;
    Alcotest.test_case "multiple tools" `Quick test_multiple_tools;
    Alcotest.test_case "text vs blob" `Quick test_resource_contents_text_vs_blob;
  ]);
]
