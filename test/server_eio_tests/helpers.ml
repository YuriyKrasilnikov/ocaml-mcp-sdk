open Mcp_protocol
open Mcp_server_eio

let json s = Yojson.Safe.from_string s

let echo_schema = json {|{"type":"object","properties":{"text":{"type":"string"}},"required":["text"]}|}

let echo_handler (_ctx : Context.t) (args : Yojson.Safe.t option) =
  match args with
  | Some (`Assoc fields) ->
    (match List.assoc_opt "text" fields with
     | Some (`String s) -> Ok [Content.text s]
     | _ -> Error "missing 'text'")
  | _ -> Error "expected object"

let progress_handler (ctx : Context.t) (_args : Yojson.Safe.t option) =
  Context.report_progress ctx ~progress:0.3 ();
  Context.report_progress ctx ~progress:0.7 ();
  Context.report_progress ctx ~progress:1.0 ();
  Ok [Content.text "done"]

let error_handler (_ctx : Context.t) (_args : Yojson.Safe.t option) =
  Error "intentional error"

let make_echo_tool () =
  Tool_def.make ~name:"echo" ~description:"Echo tool"
    ~schema:echo_schema ~handler:echo_handler ()

let make_progress_tool () =
  Tool_def.make ~name:"progress_tool" ~description:"Progress tool"
    ~schema:(json {|{"type":"object"}|}) ~handler:progress_handler ()

let make_error_tool () =
  Tool_def.make ~name:"fail" ~description:"Fails"
    ~schema:(json {|{"type":"object"}|}) ~handler:error_handler ()

let make_server ?(tools = [make_echo_tool ()]) ?hooks
    ?resource_list ?resource_read ?resource_templates
    ?resource_subscribe ?resource_unsubscribe
    ?prompt_list ?prompt_get ?completion ?logging_set_level () =
  Server.create ~name:"test" ~version:"1.0" ~tools ?hooks
    ?resource_list ?resource_read ?resource_templates
    ?resource_subscribe ?resource_unsubscribe
    ?prompt_list ?prompt_get ?completion ?logging_set_level ()

(* Dispatch context: server config + session state *)
type dispatch_ctx = {
  server : Server.t;
  session : Session.t;
}

let make_dispatch ?tools ?hooks
    ?resource_list ?resource_read ?resource_templates
    ?resource_subscribe ?resource_unsubscribe
    ?prompt_list ?prompt_get ?completion ?logging_set_level () =
  let server = make_server ?tools ?hooks
    ?resource_list ?resource_read ?resource_templates
    ?resource_subscribe ?resource_unsubscribe
    ?prompt_list ?prompt_get ?completion ?logging_set_level () in
  { server; session = Session.create () }

let notifications : Yojson.Safe.t list ref = ref []
let notify json = notifications := json :: !notifications
let reset_notifications () = notifications := []

let send ctx msg =
  reset_notifications ();
  let responses = ref [] in
  let send_fn json = responses := json :: !responses in
  let is_batch = String.length (String.trim msg) > 0 && (String.trim msg).[0] = '[' in
  (match Codec.decode (json msg) with
   | Error e ->
     responses := [Codec.encode_error_no_id (Error.parse_error e)]
   | Ok incoming ->
     Dispatch.handle_incoming
       ~server:ctx.server ~session:ctx.session
       ~send:send_fn ~notify ~is_cancelled:(fun () -> false) incoming);
  let rs = List.rev !responses in
  if is_batch then
    (match rs with [] -> None | xs -> Some (Codec.encode_batch xs))
  else
    (match rs with [] -> None | [x] -> Some x | xs -> Some (Codec.encode_batch xs))

let send_json ctx j =
  reset_notifications ();
  let responses = ref [] in
  let send_fn json = responses := json :: !responses in
  let is_batch = match j with `List _ -> true | _ -> false in
  (match Codec.decode j with
   | Error e ->
     responses := [Codec.encode_error_no_id (Error.parse_error e)]
   | Ok incoming ->
     Dispatch.handle_incoming
       ~server:ctx.server ~session:ctx.session
       ~send:send_fn ~notify ~is_cancelled:(fun () -> false) incoming);
  let rs = List.rev !responses in
  if is_batch then
    (match rs with [] -> None | xs -> Some (Codec.encode_batch xs))
  else
    (match rs with [] -> None | [x] -> Some x | xs -> Some (Codec.encode_batch xs))

let get_result_field field = function
  | Some (`Assoc fields) ->
    (match List.assoc_opt "result" fields with
     | Some (`Assoc r) -> List.assoc_opt field r
     | _ -> None)
  | _ -> None

let is_error_response = function
  | Some (`Assoc fields) -> List.mem_assoc "error" fields
  | _ -> false

let get_error_code = function
  | Some (`Assoc fields) ->
    (match List.assoc_opt "error" fields with
     | Some (`Assoc e) ->
       (match List.assoc_opt "code" e with Some (`Int c) -> Some c | _ -> None)
     | _ -> None)
  | _ -> None

let get_response_id = function
  | Some (`Assoc fields) ->
    (match List.assoc_opt "id" fields with
     | Some (`Int i) -> Some (Id.Int i)
     | Some (`String s) -> Some (Id.String s)
     | _ -> None)
  | _ -> None

let init_sequence ctx =
  let _ = send ctx
    {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"test","version":"1.0"}}}|} in
  let _ = send ctx
    {|{"jsonrpc":"2.0","method":"notifications/initialized"}|} in
  ()

let make_recv stdin_flow =
  let reader = Eio.Buf_read.of_flow ~max_size:(10*1024*1024) stdin_flow in
  fun () : Transport.recv_result ->
    try
      let line = Eio.Buf_read.line reader in
      match Framing.decode line with
      | Some json -> Message json
      | None -> Parse_error line
    with End_of_file -> Closed

let make_send stdout_flow result_ref =
  fun (j : Yojson.Safe.t) : Transport.send_result ->
    let s = Framing.encode j in
    result_ref := s :: !result_ref;
    Eio.Flow.copy_string s stdout_flow;
    Ok ()

let run_stdio_with_lines ~server (input_lines : string list) : string list =
  let result = ref [] in
  Eio_mock.Backend.run @@ fun () ->
  let clock = Eio_mock.Clock.make () in
  Eio.Switch.run @@ fun sw ->
  let stdin_flow = Eio_mock.Flow.make "stdin" in
  let stdout_flow = Eio_mock.Flow.make "stdout" in
  let actions = List.map (fun l -> `Return (l ^ "\n")) input_lines @ [`Raise End_of_file] in
  Eio_mock.Flow.on_read stdin_flow actions;
  let recv = make_recv stdin_flow in
  let send = make_send stdout_flow result in
  Stdio_loop.run ~sw ~server ~clock ~recv ~send ();
  List.rev !result

let count_notifications method_name =
  List.length (List.filter (fun j ->
    match j with `Assoc fields ->
      (match List.assoc_opt "method" fields with
       | Some (`String m) -> m = method_name | _ -> false)
    | _ -> false
  ) !notifications)
