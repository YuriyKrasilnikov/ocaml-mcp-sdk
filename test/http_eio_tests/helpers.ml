open Mcp_protocol
open Mcp_server_eio
open Mcp_http_eio

let json s = Yojson.Safe.from_string s

(* ── Response types ──────────────────────────────────────────── *)

type http_response = {
  status : int;
  headers : (string * string) list;
  body : string;
}

type sse_event = {
  data : string;
  id : string option;
  event_type : string option;
}

(* ── Server builders ─────────────────────────────────────────── *)

let echo_schema = json {|{"type":"object","properties":{"text":{"type":"string"}},"required":["text"]}|}

let echo_handler (_ctx : Context.t) (args : Yojson.Safe.t option) =
  match args with
  | Some (`Assoc fields) ->
    (match List.assoc_opt "text" fields with
     | Some (`String s) -> Ok [Content.text s]
     | _ -> Error "missing 'text'")
  | _ -> Error "expected object"

let make_echo_tool () =
  Tool_def.make ~name:"echo" ~description:"Echo tool"
    ~schema:echo_schema ~handler:echo_handler ()

let make_server ?(tools = [make_echo_tool ()]) ?hooks
    ?resource_list ?resource_read ?resource_templates
    ?resource_subscribe ?resource_unsubscribe
    ?prompt_list ?prompt_get ?completion ?logging_set_level () =
  Server.create ~name:"test" ~version:"1.0" ~tools ?hooks
    ?resource_list ?resource_read ?resource_templates
    ?resource_subscribe ?resource_unsubscribe
    ?prompt_list ?prompt_get ?completion ?logging_set_level ()

(* ── Test context ────────────────────────────────────────────── *)

type ctx = {
  cohttp : Cohttp_eio.Server.t;
  sw : Eio.Switch.t;
  clock : Eio_mock.Clock.t;
  store : Session_store.t;
}

let with_server ?(allowed_origins = ["http://localhost"]) ~server f =
  Eio_mock.Backend.run @@ fun () ->
  let clock = Eio_mock.Clock.make () in
  let store = Session_store.create () in
  let cohttp = Cohttp_eio.Server.make_response_action
    ~callback:(fun conn request body ->
      Http_handler.handle ~server ~store ~clock ~allowed_origins conn request body)
    () in
  Eio.Switch.run @@ fun sw ->
  f { cohttp; sw; clock; store }

(* ── Raw HTTP ────────────────────────────────────────────────── *)

let build_raw_request ~method_ ~path ~headers ~body =
  let buf = Buffer.create 256 in
  Buffer.add_string buf (Printf.sprintf "%s %s HTTP/1.1\r\n" method_ path);
  Buffer.add_string buf "Host: localhost\r\n";
  List.iter (fun (k, v) ->
    Buffer.add_string buf (Printf.sprintf "%s: %s\r\n" k v)
  ) headers;
  if String.length body > 0 then
    Buffer.add_string buf (Printf.sprintf "Content-Length: %d\r\n" (String.length body));
  Buffer.add_string buf "Connection: close\r\n";
  Buffer.add_string buf "\r\n";
  Buffer.add_string buf body;
  Buffer.contents buf

(* ── Response parsing ────────────────────────────────────────── *)

let parse_raw_response raw =
  let header_end = try Str.search_forward (Str.regexp "\r\n\r\n") raw 0 with Not_found -> String.length raw in
  let header_part = String.sub raw 0 header_end in
  let body = if header_end + 4 <= String.length raw then String.sub raw (header_end + 4) (String.length raw - header_end - 4) else "" in
  let lines = String.split_on_char '\n' (String.trim header_part) in
  let status = match lines with
    | status_line :: _ ->
      (try Scanf.sscanf status_line "HTTP/%_s %d %_s@\r" (fun code -> code)
       with _ -> try Scanf.sscanf status_line "HTTP/%_s %d" (fun code -> code)
       with _ -> 0)
    | [] -> 0 in
  let headers = List.filter_map (fun line ->
    let line = String.trim line in
    match String.index_opt line ':' with
    | Some i ->
      let key = String.trim (String.sub line 0 i) in
      let value = String.trim (String.sub line (i+1) (String.length line - i - 1)) in
      Some (String.lowercase_ascii key, value)
    | None -> None
  ) (match lines with _ :: rest -> rest | [] -> []) in
  { status; headers; body }

(* ── Chunk large requests for mock flow ──────────────────────── *)

let chunk_string s =
  let len = String.length s in
  let chunk_size = 4096 in
  let rec loop pos acc =
    if pos >= len then List.rev acc
    else
      let size = min chunk_size (len - pos) in
      loop (pos + size) (`Return (String.sub s pos size) :: acc)
  in
  loop 0 []

(* ── Synchronous request — for POST, DELETE, OPTIONS, error GETs *)

let send_request ctx raw_request =
  let chunks = ref [] in
  let stdin_flow = Eio_mock.Flow.make "req_in" in
  let stdout_flow = Eio_mock.Flow.make ~pp:(fun _f s -> chunks := s :: !chunks) "req_out" in
  Eio_mock.Flow.on_read stdin_flow (chunk_string raw_request @ [`Raise End_of_file]);
  let input = Eio.Buf_read.of_flow ~max_size:max_int stdin_flow in
  Eio.Buf_write.with_flow stdout_flow @@ fun output ->
  Cohttp_eio.Server.callback ctx.cohttp
    (ctx.sw, `Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
    input output;
  parse_raw_response (String.concat "" (List.rev !chunks))

(* ── Async request — for GET SSE streaming ───────────────────── *)

type pending_get = {
  chunks : string list ref;
  mutable done_ : bool;
}

let send_get_async ctx raw_request =
  let p = { chunks = ref []; done_ = false } in
  let stdin_flow = Eio_mock.Flow.make "get_in" in
  let stdout_flow = Eio_mock.Flow.make ~pp:(fun _f s -> p.chunks := s :: !(p.chunks)) "get_out" in
  Eio_mock.Flow.on_read stdin_flow (chunk_string raw_request @ [`Raise End_of_file]);
  Eio.Fiber.fork ~sw:ctx.sw (fun () ->
    let input = Eio.Buf_read.of_flow ~max_size:max_int stdin_flow in
    Eio.Buf_write.with_flow stdout_flow @@ fun output ->
    Cohttp_eio.Server.callback ctx.cohttp
      (ctx.sw, `Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
      input output;
    p.done_ <- true);
  p

let wait_done p =
  while not p.done_ do Eio.Fiber.yield () done

let collect_get p =
  wait_done p;
  parse_raw_response (String.concat "" (List.rev !(p.chunks)))

(* ── High-level request functions ────────────────────────────── *)

let post ctx ?(session_id : string option) ?(origin = "http://localhost")
    ?(accept = "text/event-stream, application/json")
    ?(content_type = "application/json") body =
  let headers = [
    ("Origin", origin); ("Accept", accept); ("Content-Type", content_type);
  ] in
  let headers = match session_id with
    | Some sid -> ("Mcp-Session-Id", sid) :: headers | None -> headers in
  send_request ctx (build_raw_request ~method_:"POST" ~path:"/mcp" ~headers ~body)

let build_get_raw ?(session_id : string option) ?(origin = "http://localhost")
    ?(last_event_id : string option) () =
  let headers = [("Origin", origin); ("Accept", "text/event-stream")] in
  let headers = match session_id with
    | Some sid -> ("Mcp-Session-Id", sid) :: headers | None -> headers in
  let headers = match last_event_id with
    | Some id -> ("Last-Event-ID", id) :: headers | None -> headers in
  build_raw_request ~method_:"GET" ~path:"/mcp" ~headers ~body:""

let get ctx ?session_id ?origin ?last_event_id () =
  send_request ctx (build_get_raw ?session_id ?origin ?last_event_id ())

let get_streaming ctx ?session_id ?origin ?last_event_id () =
  send_get_async ctx (build_get_raw ?session_id ?origin ?last_event_id ())

let delete ctx ?(session_id : string option) ?(origin = "http://localhost") () =
  let headers = [("Origin", origin)] in
  let headers = match session_id with
    | Some sid -> ("Mcp-Session-Id", sid) :: headers | None -> headers in
  send_request ctx (build_raw_request ~method_:"DELETE" ~path:"/mcp" ~headers ~body:"")

let request ctx ~method_ ?(origin = "http://localhost") () =
  send_request ctx (build_raw_request ~method_ ~path:"/mcp" ~headers:[("Origin", origin)] ~body:"")

(* ── Convenience ─────────────────────────────────────────────── *)

let init_request =
  {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"test","version":"1.0"}}}|}

let initialized_notification =
  {|{"jsonrpc":"2.0","method":"notifications/initialized"}|}

let ping_request ?(id = 2) () =
  Printf.sprintf {|{"jsonrpc":"2.0","id":%d,"method":"ping"}|} id

let tools_call_request ?(id = 2) name args =
  Printf.sprintf {|{"jsonrpc":"2.0","id":%d,"method":"tools/call","params":{"name":"%s","arguments":%s}}|} id name args

let tools_list_request ?(id = 2) () =
  Printf.sprintf {|{"jsonrpc":"2.0","id":%d,"method":"tools/list"}|} id

let init_session ctx =
  let r = post ctx init_request in
  let sid = match List.assoc_opt "mcp-session-id" r.headers with
    | Some s -> s | None -> failwith "no session id" in
  let _ = post ctx ~session_id:sid initialized_notification in
  sid

(* ── SSE parsing ─────────────────────────────────────────────── *)

let parse_sse_events (r : http_response) : sse_event list =
  let parts = Str.split (Str.regexp "\n\n") r.body in
  List.filter_map (fun part ->
    let lines = String.split_on_char '\n' (String.trim part) in
    if lines = [] || List.for_all (fun l -> l = "" || l.[0] = ':') lines then None
    else
      let data = ref "" in
      let id = ref None in
      let event_type = ref None in
      List.iter (fun line ->
        if String.length line > 6 && String.sub line 0 6 = "data: " then
          data := String.sub line 6 (String.length line - 6)
        else if String.length line > 4 && String.sub line 0 4 = "id: " then
          id := Some (String.sub line 4 (String.length line - 4))
        else if String.length line > 7 && String.sub line 0 7 = "event: " then
          event_type := Some (String.sub line 7 (String.length line - 7))
      ) lines;
      if !data = "" then None
      else Some { data = !data; id = !id; event_type = !event_type }
  ) parts

(* ── Header helpers ──────────────────────────────────────────── *)

let get_header r key =
  List.assoc_opt (String.lowercase_ascii key) r.headers

let header_contains r key substring =
  match get_header r key with
  | Some s -> (try ignore (Str.search_forward (Str.regexp_string substring) s 0); true with Not_found -> false)
  | None -> false

(* ── Session access for GET tests ────────────────────────────── *)

let close_session_stream ctx session_id =
  match Session_store.find ctx.store session_id with
  | Some hs -> Eio.Stream.add hs.Http_session.notification_stream `Close
  | None -> ()

let push_session_event ctx session_id json =
  match Session_store.find ctx.store session_id with
  | Some hs -> Eio.Stream.add hs.Http_session.notification_stream (`Event json)
  | None -> ()
