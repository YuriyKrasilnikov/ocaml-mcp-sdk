(** Streamable HTTP server for MCP.

    Session-aware throughout. Writer fiber is sole owner of oc.
    All events stored in per-session resumability buffer.
    Event IDs from per-session counter. Single writer pattern
    via stream channel — dispatch and timeout never touch oc. *)

open Mcp_protocol

type stream_msg = Event of Yojson.Safe.t | Close

let chunked_write oc data =
  let len = String.length data in
  if len > 0 then begin
    Eio.Buf_write.string oc (Printf.sprintf "%x\r\n" len);
    Eio.Buf_write.string oc data;
    Eio.Buf_write.string oc "\r\n";
    Eio.Buf_write.flush oc
  end

let chunked_close oc =
  Eio.Buf_write.string oc "0\r\n\r\n";
  Eio.Buf_write.flush oc

let sse_response_headers ?(extra = []) () =
  Http.Header.of_list
    (("content-type", "text/event-stream")
     :: ("cache-control", "no-cache")
     :: ("transfer-encoding", "chunked")
     :: extra)

let read_body (body : _ Eio.Flow.source) =
  Eio.Buf_read.of_flow ~max_size:(1024 * 1024) body
  |> Eio.Buf_read.take_all

let is_initialize messages =
  List.exists (fun json ->
    match Codec.decode json with
    | Ok (Codec.Request (_, Codec.Initialize _)) -> true
    | _ -> false
  ) messages

let is_response json =
  match json with
  | `Assoc fields ->
    List.mem_assoc "id" fields
    && (List.mem_assoc "result" fields || List.mem_assoc "error" fields)
    && not (List.mem_assoc "method" fields)
  | _ -> false

(** Writer fiber: sole owner of oc. Gets event IDs from session store. *)
let writer_loop ~oc ~stream ~store ~session_id =
  let rec loop () =
    match Eio.Stream.take stream with
    | Event json ->
      let eid = Session_store.next_event_id store session_id in
      Session_store.store_event store session_id eid json;
      let data = Sse.format ~id:(string_of_int eid) ~event:"message"
        (Yojson.Safe.to_string json) in
      (try chunked_write oc data with _ -> ());
      loop ()
    | Close ->
      (try chunked_close oc with _ -> ())
  in
  loop ()

(** Dispatch messages via stream channel. Never touches oc. *)
let dispatch_to_stream ~dispatch ~stream ~notify messages =
  let responses = List.filter_map (fun json ->
    match Codec.decode json with
    | Error msg -> Some (Codec.encode_error Id.Null (Error.invalid_request msg))
    | Ok (Codec.Notification _) -> None
    | Ok (Codec.Response _) -> None
    | Ok (Codec.Request (id, method_)) -> dispatch ~notify ?peer:None id method_
  ) messages in
  List.iter (fun resp -> Eio.Stream.add stream (Event resp)) responses;
  Eio.Stream.add stream Close

(** Expert handler: session-aware single writer. *)
let expert_handler ~dispatch ~oc ~store ~session_id ?request_timeout messages =
  let stream = Eio.Stream.create 100 in
  let last_activity = ref (Unix.gettimeofday ()) in
  let notify json =
    if Session_store.check_notify_rate store session_id then begin
      last_activity := Unix.gettimeofday ();
      Eio.Stream.add stream (Event json)
    end
  in
  try
    Eio.Fiber.both
      (fun () -> writer_loop ~oc ~stream ~store ~session_id)
      (fun () ->
        match request_timeout with
        | None -> dispatch_to_stream ~dispatch ~stream ~notify messages
        | Some timeout ->
          Eio.Fiber.first
            (fun () -> dispatch_to_stream ~dispatch ~stream ~notify messages)
            (fun () ->
              let rec watch () =
                Eio_unix.sleep 0.5;
                if Unix.gettimeofday () -. !last_activity > timeout then begin
                  Eio.Stream.add stream (Event
                    (Codec.encode_error Id.Null (Error.internal_error "request timeout")));
                  Eio.Stream.add stream Close
                end else watch ()
              in
              watch ()))
  with _ -> ()

let create ~dispatch ?(stateful = false) ?(allowed_origins = [])
    ?(auth = fun _ -> true) ?rate_limit ?request_timeout
    ?notify_rate_limit ?on_get_stream () =
  let store = Session_store.create ?rate_limit ?notify_rate_limit () in
  let has_sessions = Atomic.make false in
  let stateless_session = if not stateful then Some (Session_store.add store) else None in
  let global_limiter = match rate_limit with
    | Some rate -> Some (Rate_limiter.create ~rate)
    | None -> None
  in

  let get_session_id headers =
    if not stateful then stateless_session
    else if not (Atomic.get has_sessions) then None
    else match Cohttp.Header.get headers "mcp-session-id" with
      | Some sid when Session_store.mem store sid -> Some sid
      | _ -> None
  in

  let check_rate sid =
    match sid with
    | Some sid -> Session_store.check_rate store sid
    | None ->
      match global_limiter with
      | Some rl -> Rate_limiter.check rl
      | None -> true
  in

  let respond status body =
    `Response (Cohttp_eio.Server.respond_string ~status ~body ())
  in

  let respond_json status body =
    `Response (Cohttp_eio.Server.respond_string ~status
      ~headers:(Http.Header.of_list [("content-type", "application/json")]) ~body ())
  in

  let callback _conn (request : Http.Request.t) body =
    let headers = request.headers in

    if not (Origin.check ~allowed_origins headers) then
      respond `Forbidden "Forbidden: Origin not allowed"
    else if not (auth request) then
      `Response (Cohttp_eio.Server.respond_string ~status:`Unauthorized
        ~headers:(Http.Header.of_list [("www-authenticate", "Bearer")]) ~body:"" ())
    else
      let session_id = get_session_id headers in
      if not (check_rate session_id) then
        respond `Too_many_requests ""
      else

    match request.meth with
    | `POST ->
      let body_str = read_body body in
      (match Handler.classify_body body_str with
       | Handler.Invalid msg ->
         respond_json `Bad_request
           (Yojson.Safe.to_string (Codec.encode_error Id.Null (Error.parse_error msg)))

       | Handler.Notifications_only _ ->
         if stateful && Atomic.get has_sessions && session_id = None then
           respond `Bad_request ""
         else
           respond `Accepted ""

       | Handler.Responses _ ->
         if stateful && Atomic.get has_sessions && session_id = None then
           respond `Bad_request ""
         else
           respond `Accepted ""

       | Handler.Requests messages ->
         let is_init = is_initialize messages in
         if stateful && Atomic.get has_sessions && not is_init && session_id = None then
           match Cohttp.Header.get headers "mcp-session-id" with
           | None -> respond `Bad_request ""
           | Some _ -> respond `Not_found ""
         else
           let (sid, extra) =
             if stateful && is_init then begin
               let sid = Session_store.add store in
               Atomic.set has_sessions true;
               (sid, [("mcp-session-id", sid)])
             end else
               match session_id with
               | Some sid -> (sid, [])
               | None -> (Option.get stateless_session, [])
           in
           `Expert (
             Http.Response.make ~status:`OK ~headers:(sse_response_headers ~extra ()) (),
             fun _ic oc ->
               expert_handler ~dispatch ~oc ~store ~session_id:sid ?request_timeout messages))

    | `DELETE ->
      if stateful then
        match Cohttp.Header.get headers "mcp-session-id" with
        | Some sid when Session_store.mem store sid ->
          Session_store.remove store sid;
          respond `OK ""
        | _ -> respond `Not_found ""
      else
        `Response (Cohttp_eio.Server.respond_string ~status:`Method_not_allowed
          ~headers:(Http.Header.of_list [("allow", "POST")]) ~body:"" ())

    | `GET ->
      (match on_get_stream with
       | None ->
         `Response (Cohttp_eio.Server.respond_string ~status:`Method_not_allowed
           ~headers:(Http.Header.of_list [("allow", "POST")]) ~body:"" ())
       | Some setup ->
         let sid = match session_id with
           | Some s -> s | None -> Option.get stateless_session in
         let stream = Eio.Stream.create 100 in
         let close_promise, close_resolver = Eio.Promise.create () in
         let push json =
           if not (is_response json) then
             Eio.Stream.add stream (Event json) in
         let close () = Eio.Promise.resolve close_resolver () in
         (* Replay missed events *)
         let last_event_id =
           match Cohttp.Header.get headers "last-event-id" with
           | Some s -> (try int_of_string s with _ -> 0)
           | None -> 0 in
         if last_event_id > 0 then begin
           let missed = Session_store.replay store sid last_event_id in
           List.iter (fun (json, _eid) -> Eio.Stream.add stream (Event json)) missed
         end;
         setup ~push ~close;
         `Expert (
           Http.Response.make ~status:`OK ~headers:(sse_response_headers ()) (),
           fun _ic oc ->
             try
               Eio.Fiber.first
                 (fun () ->
                   let rec loop () =
                     match Eio.Stream.take stream with
                     | Event json ->
                       let eid = Session_store.next_event_id store sid in
                       Session_store.store_event store sid eid json;
                       chunked_write oc (Sse.format ~id:(string_of_int eid)
                         ~event:"message" (Yojson.Safe.to_string json));
                       loop ()
                     | Close -> chunked_close oc
                   in
                   loop ())
                 (fun () ->
                   Eio.Promise.await close_promise;
                   Eio.Stream.add stream Close)
             with _ -> ()))

    | _ ->
      `Response (Cohttp_eio.Server.respond_string ~status:`Method_not_allowed
        ~headers:(Http.Header.of_list [("allow", "POST, GET, DELETE")]) ~body:"" ())
  in

  Cohttp_eio.Server.make_response_action ~callback ()
