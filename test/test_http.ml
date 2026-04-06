(* Tests for mcp-transport-http *)

open Mcp_transport_http

(* ══════════════════════════════════════════════════════════════ *)
(* SSE + Session + Origin (unchanged, quick)                     *)
(* ══════════════════════════════════════════════════════════════ *)

let test_sse_format () = Alcotest.(check string) "full" "id: 1\nevent: e\ndata: d\n\n" (Sse.format ~id:"1" ~event:"e" "d")
let test_session_valid () = Alcotest.(check bool) "valid" true (Session.is_valid (Session.generate ()))
let test_session_unique () =
  let ids = List.init 100 (fun _ -> Session.generate ()) in
  Alcotest.(check int) "100" 100 (List.length (List.sort_uniq String.compare ids))
let test_origin_allowed () =
  Alcotest.(check bool) "ok" true (Origin.check ~allowed_origins:["http://localhost"] (Http.Header.of_list [("origin","http://localhost")]))
let test_origin_forbidden () =
  Alcotest.(check bool) "no" false (Origin.check ~allowed_origins:["http://localhost"] (Http.Header.of_list [("origin","http://evil.com")]))

(* ══════════════════════════════════════════════════════════════ *)
(* Session Store                                                 *)
(* ══════════════════════════════════════════════════════════════ *)

(* Happy: add + mem + lifecycle *)
let test_store_lifecycle () =
  let s = Session_store.create () in
  let id = Session_store.add s in
  Alcotest.(check bool) "mem" true (Session_store.mem s id);
  Alcotest.(check bool) "created" true (Session_store.get_state s id = Some Session_store.Created);
  Session_store.set_initialized s id;
  Alcotest.(check bool) "initialized" true (Session_store.get_state s id = Some Session_store.Initialized)

(* Happy: remove *)
let test_store_remove () =
  let s = Session_store.create () in
  let id = Session_store.add s in
  Session_store.remove s id;
  Alcotest.(check bool) "gone" false (Session_store.mem s id)

(* Negative: unknown *)
let test_store_unknown () =
  let s = Session_store.create () in
  Alcotest.(check bool) "no" false (Session_store.mem s "bogus")

(* Invariant: event counter increments per session *)
let test_store_event_counter () =
  let s = Session_store.create () in
  let id = Session_store.add s in
  Alcotest.(check int) "1" 1 (Session_store.next_event_id s id);
  Alcotest.(check int) "2" 2 (Session_store.next_event_id s id);
  Alcotest.(check int) "3" 3 (Session_store.next_event_id s id)

(* Invariant: event counter independent per session *)
let test_store_event_counter_independent () =
  let s = Session_store.create () in
  let id1 = Session_store.add s in
  let id2 = Session_store.add s in
  Alcotest.(check int) "s1:1" 1 (Session_store.next_event_id s id1);
  Alcotest.(check int) "s2:1" 1 (Session_store.next_event_id s id2);
  Alcotest.(check int) "s1:2" 2 (Session_store.next_event_id s id1)

(* Happy: store + replay events *)
let test_store_resumability () =
  let s = Session_store.create ~max_replay_events:10 () in
  let id = Session_store.add s in
  Session_store.store_event s id 1 (`String "a");
  Session_store.store_event s id 2 (`String "b");
  Session_store.store_event s id 3 (`String "c");
  let replayed = Session_store.replay s id 1 in
  Alcotest.(check int) "2 events" 2 (List.length replayed)

(* Boundary: replay from 0 → all *)
let test_store_replay_all () =
  let s = Session_store.create ~max_replay_events:10 () in
  let id = Session_store.add s in
  Session_store.store_event s id 1 (`String "a");
  Session_store.store_event s id 2 (`String "b");
  let replayed = Session_store.replay s id 0 in
  Alcotest.(check int) "2 events" 2 (List.length replayed)

(* Boundary: replay empty *)
let test_store_replay_empty () =
  let s = Session_store.create ~max_replay_events:10 () in
  let id = Session_store.add s in
  let replayed = Session_store.replay s id 0 in
  Alcotest.(check int) "0 events" 0 (List.length replayed)

(* Happy: rate limiter per session *)
let test_store_rate_limit () =
  let s = Session_store.create ~rate_limit:2 () in
  let id = Session_store.add s in
  Alcotest.(check bool) "1" true (Session_store.check_rate s id);
  Alcotest.(check bool) "2" true (Session_store.check_rate s id);
  Alcotest.(check bool) "3" false (Session_store.check_rate s id)

(* Happy: notify limiter per session *)
let test_store_notify_limit () =
  let s = Session_store.create ~notify_rate_limit:3 () in
  let id = Session_store.add s in
  Alcotest.(check bool) "1" true (Session_store.check_notify_rate s id);
  Alcotest.(check bool) "2" true (Session_store.check_notify_rate s id);
  Alcotest.(check bool) "3" true (Session_store.check_notify_rate s id);
  Alcotest.(check bool) "4" false (Session_store.check_notify_rate s id)

(* Invariant: unique IDs *)
let test_store_unique_ids () =
  let s = Session_store.create () in
  let ids = List.init 50 (fun _ -> Session_store.add s) in
  Alcotest.(check int) "50" 50 (List.length (List.sort_uniq String.compare ids))

(* Idempotent: set_initialized twice *)
let test_store_init_idempotent () =
  let s = Session_store.create () in
  let id = Session_store.add s in
  Session_store.set_initialized s id;
  Session_store.set_initialized s id;
  Alcotest.(check bool) "still" true (Session_store.get_state s id = Some Session_store.Initialized)

(* Combinatorial: full lifecycle *)
let test_store_full_lifecycle () =
  let s = Session_store.create ~rate_limit:10 ~notify_rate_limit:10 ~max_replay_events:5 () in
  let id = Session_store.add s in
  Alcotest.(check bool) "created" true (Session_store.get_state s id = Some Session_store.Created);
  Session_store.set_initialized s id;
  let eid = Session_store.next_event_id s id in
  Session_store.store_event s id eid (`String "test");
  Alcotest.(check int) "1 replay" 1 (List.length (Session_store.replay s id 0));
  Alcotest.(check bool) "rate ok" true (Session_store.check_rate s id);
  Alcotest.(check bool) "notify ok" true (Session_store.check_notify_rate s id);
  Session_store.remove s id;
  Alcotest.(check bool) "gone" false (Session_store.mem s id)

(* ══════════════════════════════════════════════════════════════ *)
(* Handler classify                                              *)
(* ══════════════════════════════════════════════════════════════ *)

let test_classify_request () =
  match Handler.classify_body {|{"jsonrpc":"2.0","id":1,"method":"ping"}|} with
  | Handler.Requests [_] -> () | _ -> Alcotest.fail "request"

let test_classify_notification () =
  match Handler.classify_body {|{"jsonrpc":"2.0","method":"notifications/initialized"}|} with
  | Handler.Notifications_only [_] -> () | _ -> Alcotest.fail "notif"

let test_classify_response () =
  match Handler.classify_body {|{"jsonrpc":"2.0","id":1,"result":{}}|} with
  | Handler.Responses [_] -> () | _ -> Alcotest.fail "response"

let test_classify_invalid () =
  match Handler.classify_body "not json" with
  | Handler.Invalid _ -> () | _ -> Alcotest.fail "invalid"

let test_classify_init_batch () =
  match Handler.classify_body {|[{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}},{"jsonrpc":"2.0","id":2,"method":"ping"}]|} with
  | Handler.Invalid _ -> () | _ -> Alcotest.fail "init in batch"

(* ══════════════════════════════════════════════════════════════ *)
(* HTTP Server integration                                       *)
(* ══════════════════════════════════════════════════════════════ *)

open Mcp_protocol

let echo_tool = Mcp_sdk.Tool_def.make
  ~name:"echo" ~description:"Echo"
  ~schema:(Yojson.Safe.from_string {|{"type":"object","properties":{"text":{"type":"string"}}}|})
  ~handler:(fun _notify _peer args ->
    match args with
    | Some (`Assoc f) -> (match List.assoc_opt "text" f with
      | Some (`String s) -> Ok [Content.text s] | _ -> Error "missing text")
    | _ -> Error "object")
  ()

let progress_tool = Mcp_sdk.Tool_def.make
  ~name:"slow" ~description:"Progress"
  ~schema:(Yojson.Safe.from_string {|{"type":"object"}|})
  ~handler:(fun notify _peer _args ->
    notify (Progress.yojson_of_notification
      { token = Id.Int 1; progress = 0.5; total = Some 1.0; message = Some "half" });
    notify (Progress.yojson_of_notification
      { token = Id.Int 1; progress = 1.0; total = Some 1.0; message = Some "done" });
    Ok [Content.text "finished"])
  ()

let sleep_tool = Mcp_sdk.Tool_def.make
  ~name:"sleepy" ~description:"Sleeps"
  ~schema:(Yojson.Safe.from_string {|{"type":"object"}|})
  ~handler:(fun _notify _peer _args -> Eio_unix.sleep 3.0; Ok [Content.text "woke"])
  ()

let progress_sleep_tool = Mcp_sdk.Tool_def.make
  ~name:"progress_sleep" ~description:"Sleep with progress"
  ~schema:(Yojson.Safe.from_string {|{"type":"object"}|})
  ~handler:(fun notify _peer _args ->
    for i = 1 to 3 do Eio_unix.sleep 0.5;
      notify (Progress.yojson_of_notification {
        token = Id.Int 1; progress = float_of_int i; total = Some 3.0; message = None })
    done; Ok [Content.text "done"])
  ()

let test_server = Mcp_sdk.Server.create ~name:"t" ~version:"0.1.0"
  ~tools:[echo_tool; progress_tool; sleep_tool; progress_sleep_tool] ()
let test_dispatch ~notify ?peer id m = Mcp_sdk.Dispatch.handle test_server ~notify ?peer id m

let http_post ~sw ~client ~port body_str =
  let uri = Uri.of_string (Printf.sprintf "http://127.0.0.1:%d/" port) in
  let headers = Http.Header.of_list [
    ("content-type","application/json");("accept","application/json, text/event-stream");("connection","close")] in
  Cohttp_eio.Client.call client ~sw ~headers ~body:(Cohttp_eio.Body.of_string body_str) `POST uri

let body_to_string body =
  Eio.Buf_read.of_flow ~max_size:(1024*1024) body |> Eio.Buf_read.take_all

let data_lines body_str =
  String.split_on_char '\n' body_str
  |> List.filter (fun l -> String.length l > 6 && String.sub l 0 6 = "data: ")

let with_server ~port ?(stateful=false) ?(allowed_origins=[]) ?auth ?rate_limit
    ?request_timeout ?notify_rate_limit ?on_get_stream f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let stop, resolve_stop = Eio.Promise.create () in
  Eio.Fiber.fork_daemon ~sw (fun () ->
    let addr = `Tcp (Eio.Net.Ipaddr.V4.loopback, port) in
    let socket = Eio.Net.listen net ~sw ~backlog:8 ~reuse_addr:true addr in
    let srv = Http_server.create ~dispatch:test_dispatch ~stateful ~allowed_origins
      ?auth ?rate_limit ?request_timeout ?notify_rate_limit ?on_get_stream () in
    Cohttp_eio.Server.run socket srv ~stop ~on_error:(fun _ -> ());
    `Stop_daemon);
  Eio.Fiber.yield ();
  let client = Cohttp_eio.Client.make ~https:None net in
  f ~sw ~client;
  Eio.Promise.resolve resolve_stop ()

let init_body = {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|}

(* ── POST basics ─────────────────────────────────────────── *)

let test_http_init () =
  with_server ~port:22001 (fun ~sw ~client ->
    let resp, body = http_post ~sw ~client ~port:22001 init_body in
    Alcotest.(check int) "200" 200 (Http.Response.status resp |> Http.Status.to_int);
    Alcotest.(check bool) "has data" true (List.length (data_lines (body_to_string body)) > 0))

let test_http_notif () =
  with_server ~port:22002 (fun ~sw ~client ->
    let resp, _ = http_post ~sw ~client ~port:22002 {|{"jsonrpc":"2.0","method":"notifications/initialized"}|} in
    Alcotest.(check int) "202" 202 (Http.Response.status resp |> Http.Status.to_int))

let test_http_invalid () =
  with_server ~port:22003 (fun ~sw ~client ->
    let resp, _ = http_post ~sw ~client ~port:22003 "not json" in
    Alcotest.(check int) "400" 400 (Http.Response.status resp |> Http.Status.to_int))

let test_http_response_202 () =
  with_server ~port:22004 (fun ~sw ~client ->
    let resp, _ = http_post ~sw ~client ~port:22004 {|{"jsonrpc":"2.0","id":1,"result":{}}|} in
    Alcotest.(check int) "202" 202 (Http.Response.status resp |> Http.Status.to_int))

let test_http_empty () =
  with_server ~port:22005 (fun ~sw ~client ->
    let resp, _ = http_post ~sw ~client ~port:22005 "" in
    Alcotest.(check int) "400" 400 (Http.Response.status resp |> Http.Status.to_int))

let test_http_init_batch () =
  with_server ~port:22006 (fun ~sw ~client ->
    let resp, _ = http_post ~sw ~client ~port:22006
      (Printf.sprintf {|[%s,{"jsonrpc":"2.0","id":2,"method":"ping"}]|} init_body) in
    Alcotest.(check int) "400" 400 (Http.Response.status resp |> Http.Status.to_int))

(* ── SSE streaming ───────────────────────────────────────── *)

let test_http_sse_streaming () =
  with_server ~port:22010 (fun ~sw ~client ->
    let resp, body = http_post ~sw ~client ~port:22010
      {|{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"slow"}}|} in
    Alcotest.(check string) "sse" "text/event-stream"
      (Http.Header.get (Http.Response.headers resp) "content-type" |> Option.value ~default:"");
    Alcotest.(check int) "3 events" 3 (List.length (data_lines (body_to_string body))))

let test_http_simple_sse () =
  with_server ~port:22011 (fun ~sw ~client ->
    let _, body = http_post ~sw ~client ~port:22011
      {|{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"echo","arguments":{"text":"hi"}}}|} in
    Alcotest.(check int) "1 event" 1 (List.length (data_lines (body_to_string body))))

let test_http_batch () =
  with_server ~port:22012 (fun ~sw ~client ->
    let _, body = http_post ~sw ~client ~port:22012
      {|[{"jsonrpc":"2.0","id":1,"method":"ping"},{"jsonrpc":"2.0","id":2,"method":"tools/list"}]|} in
    Alcotest.(check int) "2 events" 2 (List.length (data_lines (body_to_string body))))

let test_http_sse_valid_json () =
  with_server ~port:22013 (fun ~sw ~client ->
    let _, body = http_post ~sw ~client ~port:22013
      {|{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"slow"}}|} in
    data_lines (body_to_string body) |> List.iter (fun l ->
      match Yojson.Safe.from_string (String.sub l 6 (String.length l - 6)) with
      | `Assoc _ -> () | _ -> Alcotest.fail "json"))

let test_http_sse_last_response () =
  with_server ~port:22014 (fun ~sw ~client ->
    let _, body = http_post ~sw ~client ~port:22014
      {|{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"slow"}}|} in
    let lines = data_lines (body_to_string body) in
    let last = List.nth lines (List.length lines - 1) in
    match Yojson.Safe.from_string (String.sub last 6 (String.length last - 6)) with
    | `Assoc f -> Alcotest.(check bool) "result" true (List.mem_assoc "result" f)
    | _ -> Alcotest.fail "response")

let test_http_idempotent () =
  with_server ~port:22015 (fun ~sw ~client ->
    let b = {|{"jsonrpc":"2.0","id":1,"method":"ping"}|} in
    let _, b1 = http_post ~sw ~client ~port:22015 b in
    let _, b2 = http_post ~sw ~client ~port:22015 b in
    (* Event IDs differ (session counter), but data content same *)
    let extract_data body_str = data_lines body_str
      |> List.map (fun l -> String.sub l 6 (String.length l - 6)) in
    Alcotest.(check (list string)) "same content"
      (extract_data (body_to_string b1)) (extract_data (body_to_string b2)))

(* ── Session management ──────────────────────────────────── *)

let test_http_session_init () =
  with_server ~port:22020 ~stateful:true (fun ~sw ~client ->
    let resp, _ = http_post ~sw ~client ~port:22020 init_body in
    Alcotest.(check int) "200" 200 (Http.Response.status resp |> Http.Status.to_int);
    match Http.Header.get (Http.Response.headers resp) "mcp-session-id" with
    | Some s -> Alcotest.(check bool) "valid" true (Session.is_valid s)
    | None -> Alcotest.fail "no sid")

let test_http_session_lifecycle () =
  with_server ~port:22021 ~stateful:true (fun ~sw ~client ->
    let r1, _ = http_post ~sw ~client ~port:22021 init_body in
    let sid = match Http.Header.get (Http.Response.headers r1) "mcp-session-id" with
      | Some s -> s | None -> Alcotest.failf "no sid" in
    let uri = Uri.of_string "http://127.0.0.1:22021/" in
    let mk h = Http.Header.of_list (("content-type","application/json")::("accept","application/json, text/event-stream")::("connection","close")::h) in
    let r2, _ = Cohttp_eio.Client.call client ~sw ~headers:(mk [("mcp-session-id",sid)])
      ~body:(Cohttp_eio.Body.of_string {|{"jsonrpc":"2.0","id":2,"method":"ping"}|}) `POST uri in
    Alcotest.(check int) "ping 200" 200 (Http.Response.status r2 |> Http.Status.to_int);
    let r3, _ = Cohttp_eio.Client.call client ~sw ~headers:(Http.Header.of_list [("mcp-session-id",sid)]) `DELETE uri in
    Alcotest.(check int) "del 200" 200 (Http.Response.status r3 |> Http.Status.to_int);
    let r4, _ = Cohttp_eio.Client.call client ~sw ~headers:(mk [("mcp-session-id",sid)])
      ~body:(Cohttp_eio.Body.of_string {|{"jsonrpc":"2.0","id":3,"method":"ping"}|}) `POST uri in
    Alcotest.(check int) "gone 404" 404 (Http.Response.status r4 |> Http.Status.to_int))

(* ── Auth + Origin + Rate + Timeout ──────────────────────── *)

let test_http_origin () =
  with_server ~port:22030 ~allowed_origins:["http://localhost"] (fun ~sw ~client ->
    let uri = Uri.of_string "http://127.0.0.1:22030/" in
    let h = Http.Header.of_list [("content-type","application/json");("origin","http://evil.com");("connection","close")] in
    let r, _ = Cohttp_eio.Client.call client ~sw ~headers:h ~body:(Cohttp_eio.Body.of_string {|{"jsonrpc":"2.0","id":1,"method":"ping"}|}) `POST uri in
    Alcotest.(check int) "403" 403 (Http.Response.status r |> Http.Status.to_int))

let test_http_auth_fail () =
  with_server ~port:22031 ~auth:(fun _ -> false) (fun ~sw ~client ->
    let r, _ = http_post ~sw ~client ~port:22031 {|{"jsonrpc":"2.0","id":1,"method":"ping"}|} in
    Alcotest.(check int) "401" 401 (Http.Response.status r |> Http.Status.to_int);
    Alcotest.(check string) "bearer" "Bearer"
      (Http.Header.get (Http.Response.headers r) "www-authenticate" |> Option.value ~default:""))

let test_http_rate_exceed () =
  with_server ~port:22032 ~rate_limit:2 (fun ~sw ~client ->
    let _ = http_post ~sw ~client ~port:22032 {|{"jsonrpc":"2.0","id":1,"method":"ping"}|} in
    let _ = http_post ~sw ~client ~port:22032 {|{"jsonrpc":"2.0","id":2,"method":"ping"}|} in
    let r, _ = http_post ~sw ~client ~port:22032 {|{"jsonrpc":"2.0","id":3,"method":"ping"}|} in
    Alcotest.(check int) "429" 429 (Http.Response.status r |> Http.Status.to_int))

let test_http_timeout () =
  with_server ~port:22033 ~request_timeout:1.0 (fun ~sw ~client ->
    let _, body = http_post ~sw ~client ~port:22033
      {|{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"sleepy"}}|} in
    let has_error = data_lines (body_to_string body) |> List.exists (fun l ->
      try match Yojson.Safe.from_string (String.sub l 6 (String.length l - 6)) with
        | `Assoc f -> List.mem_assoc "error" f | _ -> false with _ -> false) in
    Alcotest.(check bool) "timeout error" true has_error)

let test_http_timeout_progress () =
  with_server ~port:22034 ~request_timeout:1.0 (fun ~sw ~client ->
    let _, body = http_post ~sw ~client ~port:22034
      {|{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"progress_sleep"}}|} in
    let has_error = data_lines (body_to_string body) |> List.exists (fun l ->
      try match Yojson.Safe.from_string (String.sub l 6 (String.length l - 6)) with
        | `Assoc f -> List.mem_assoc "error" f | _ -> false with _ -> false) in
    Alcotest.(check bool) "no error" false has_error)

let test_http_get_405 () =
  with_server ~port:22035 (fun ~sw ~client ->
    let uri = Uri.of_string "http://127.0.0.1:22035/" in
    let r, _ = Cohttp_eio.Client.call client ~sw ~headers:(Http.Header.of_list [("accept","text/event-stream")]) `GET uri in
    Alcotest.(check int) "405" 405 (Http.Response.status r |> Http.Status.to_int))

(* ── GET SSE push ────────────────────────────────────────── *)

let test_get_sse_push () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let stop, resolve_stop = Eio.Promise.create () in
  let push_ref = ref (fun (_ : Yojson.Safe.t) -> ()) in
  let close_ref = ref (fun () -> ()) in
  Eio.Fiber.fork_daemon ~sw (fun () ->
    let addr = `Tcp (Eio.Net.Ipaddr.V4.loopback, 22040) in
    let socket = Eio.Net.listen net ~sw ~backlog:8 ~reuse_addr:true addr in
    let srv = Http_server.create ~dispatch:test_dispatch
      ~on_get_stream:(fun ~push ~close -> push_ref := push; close_ref := close) () in
    Cohttp_eio.Server.run socket srv ~stop ~on_error:(fun _ -> ());
    `Stop_daemon);
  Eio.Fiber.yield ();
  let client = Cohttp_eio.Client.make ~https:None net in
  Eio.Fiber.fork ~sw (fun () ->
    Eio_unix.sleep 0.1;
    !push_ref (Codec.encode_notification "notifications/tools/list_changed" None);
    Eio_unix.sleep 0.1;
    !close_ref ());
  let uri = Uri.of_string "http://127.0.0.1:22040/" in
  let resp, body = Cohttp_eio.Client.call client ~sw
    ~headers:(Http.Header.of_list [("accept","text/event-stream");("connection","close")]) `GET uri in
  Alcotest.(check int) "200" 200 (Http.Response.status resp |> Http.Status.to_int);
  Alcotest.(check string) "sse" "text/event-stream"
    (Http.Header.get (Http.Response.headers resp) "content-type" |> Option.value ~default:"");
  Alcotest.(check bool) "has event" true (List.length (data_lines (body_to_string body)) >= 1);
  Eio.Promise.resolve resolve_stop ()

(* ══════════════════════════════════════════════════════════════ *)
(* Runner                                                        *)
(* ══════════════════════════════════════════════════════════════ *)

let () =
  Alcotest.run "mcp-transport-http" [
    "sse_format", [Alcotest.test_case "format" `Quick test_sse_format];
    "session_id", [
      Alcotest.test_case "valid" `Quick test_session_valid;
      Alcotest.test_case "unique" `Quick test_session_unique;
    ];
    "origin", [
      Alcotest.test_case "allowed" `Quick test_origin_allowed;
      Alcotest.test_case "forbidden" `Quick test_origin_forbidden;
    ];
    "session_store", [
      Alcotest.test_case "lifecycle" `Quick test_store_lifecycle;
      Alcotest.test_case "remove" `Quick test_store_remove;
      Alcotest.test_case "unknown" `Quick test_store_unknown;
      Alcotest.test_case "event counter" `Quick test_store_event_counter;
      Alcotest.test_case "counter independent" `Quick test_store_event_counter_independent;
      Alcotest.test_case "resumability" `Quick test_store_resumability;
      Alcotest.test_case "replay all" `Quick test_store_replay_all;
      Alcotest.test_case "replay empty" `Quick test_store_replay_empty;
      Alcotest.test_case "rate limit" `Quick test_store_rate_limit;
      Alcotest.test_case "notify limit" `Quick test_store_notify_limit;
      Alcotest.test_case "unique ids" `Quick test_store_unique_ids;
      Alcotest.test_case "init idempotent" `Quick test_store_init_idempotent;
      Alcotest.test_case "full lifecycle" `Quick test_store_full_lifecycle;
    ];
    "classify", [
      Alcotest.test_case "request" `Quick test_classify_request;
      Alcotest.test_case "notification" `Quick test_classify_notification;
      Alcotest.test_case "response" `Quick test_classify_response;
      Alcotest.test_case "invalid" `Quick test_classify_invalid;
      Alcotest.test_case "init batch" `Quick test_classify_init_batch;
    ];
    "http_post", [
      Alcotest.test_case "initialize" `Quick test_http_init;
      Alcotest.test_case "notification" `Quick test_http_notif;
      Alcotest.test_case "invalid" `Quick test_http_invalid;
      Alcotest.test_case "response 202" `Quick test_http_response_202;
      Alcotest.test_case "empty body" `Quick test_http_empty;
      Alcotest.test_case "init batch" `Quick test_http_init_batch;
    ];
    "sse", [
      Alcotest.test_case "streaming" `Quick test_http_sse_streaming;
      Alcotest.test_case "simple" `Quick test_http_simple_sse;
      Alcotest.test_case "batch" `Quick test_http_batch;
      Alcotest.test_case "valid json" `Quick test_http_sse_valid_json;
      Alcotest.test_case "last response" `Quick test_http_sse_last_response;
      Alcotest.test_case "idempotent" `Quick test_http_idempotent;
    ];
    "session", [
      Alcotest.test_case "init" `Quick test_http_session_init;
      Alcotest.test_case "lifecycle" `Quick test_http_session_lifecycle;
    ];
    "gates", [
      Alcotest.test_case "origin" `Quick test_http_origin;
      Alcotest.test_case "auth fail" `Quick test_http_auth_fail;
      Alcotest.test_case "rate exceed" `Quick test_http_rate_exceed;
      Alcotest.test_case "timeout" `Slow test_http_timeout;
      Alcotest.test_case "timeout progress" `Slow test_http_timeout_progress;
      Alcotest.test_case "GET 405" `Quick test_http_get_405;
    ];
    "get_sse", [
      Alcotest.test_case "push" `Quick test_get_sse_push;
    ];
  ]
