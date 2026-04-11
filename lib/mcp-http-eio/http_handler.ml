(** HTTP request handler for MCP Streamable HTTP transport.

    Routes POST/GET/DELETE/OPTIONS to appropriate handlers.
    POST dispatches through Dispatch.handle_incoming.
    GET opens SSE notification stream.
    DELETE terminates session. *)

open Mcp_protocol
open Mcp_server_eio

let json_error_body status msg =
  Yojson.Safe.to_string (`Assoc [
    ("error", `String msg);
    ("status", `Int status)
  ])

let respond_json_error status msg =
  let body = json_error_body status msg in
  let headers = Http.Header.of_list [("Content-Type", "application/json")] in
  `Response (Cohttp_eio.Server.respond_string ~status:(`Code status) ~headers ~body ())

let respond_json status body =
  let headers = Http.Header.of_list [("Content-Type", "application/json")] in
  `Response (Cohttp_eio.Server.respond_string ~status ~headers ~body ())

let get_session_id headers =
  Http.Header.get headers "mcp-session-id"

let content_type_ok headers =
  match Http.Header.get headers "content-type" with
  | None -> false
  | Some ct ->
    try ignore (Str.search_forward (Str.regexp_string "application/json") ct 0); true
    with Not_found -> false

let wants_sse headers =
  match Http.Header.get headers "accept" with
  | None -> true
  | Some accept ->
    if String.length accept = 0 then true
    else
      try ignore (Str.search_forward (Str.regexp_string "text/event-stream") accept 0); true
      with Not_found ->
        try ignore (Str.search_forward (Str.regexp_string "*/*") accept 0); true
        with Not_found -> false

let is_initialize_json body_json =
  match body_json with
  | `Assoc fields ->
    (match List.assoc_opt "method" fields with
     | Some (`String "initialize") -> true
     | _ -> false)
  | `List items ->
    List.exists (fun item ->
      match item with
      | `Assoc fields ->
        (match List.assoc_opt "method" fields with
         | Some (`String "initialize") -> true
         | _ -> false)
      | _ -> false
    ) items
  | _ -> false

let is_batch json =
  match json with `List _ -> true | _ -> false

let has_requests_in_batch items =
  List.exists (fun item ->
    match item with
    | `Assoc fields -> List.mem_assoc "id" fields
    | _ -> false
  ) items

let has_requests json =
  match json with
  | `Assoc fields -> List.mem_assoc "id" fields
  | `List items -> has_requests_in_batch items
  | _ -> false

let classify_body json =
  match json with
  | `Assoc _ | `List _ -> Ok json
  | _ -> Error "body must be JSON object or array"

let session_id_header sid =
  [("Mcp-Session-Id", sid)]

let handle_post ~(server : Server.t) ~(store : Session_store.t) ~clock
    ~allowed_origins request body_str =
  let headers = Http.Request.headers request in
  match Origin.check headers allowed_origins with
  | Error msg -> respond_json_error 403 msg
  | Ok () ->
    if not (content_type_ok headers) then
      respond_json_error 415 "Content-Type must be application/json"
    else if String.length (String.trim body_str) = 0 then
      respond_json_error 400 "empty body"
    else
      let body_json = try Ok (Yojson.Safe.from_string body_str) with _ -> Error "invalid JSON" in
      match body_json with
      | Error msg -> respond_json_error 400 msg
      | Ok json ->
        match classify_body json with
        | Error msg -> respond_json_error 400 msg
        | Ok json ->
          (* Check for init in batch *)
          if is_batch json && is_initialize_json json then
            respond_json_error 400 "initialize MUST NOT be part of a batch"
          else
            (* Resolve or create session *)
            let now = Eio.Time.now clock in
            let http_session_result =
              match get_session_id headers with
              | Some sid ->
                (match Session_store.find store sid with
                 | None -> Error "session not found"
                 | Some hs ->
                   if Http_session.is_expired hs ~now then begin
                     Session_store.remove store sid;
                     Error "session not found"
                   end else Ok hs)
              | None ->
                if is_initialize_json json then begin
                  let hs = Http_session.create ~now () in
                  Session_store.add store hs;
                  Ok hs
                end else
                  Error "missing Mcp-Session-Id header"
            in
            match http_session_result with
            | Error "session not found" -> respond_json_error 404 "session not found"
            | Error msg -> respond_json_error 400 msg
            | Ok hs ->
              let sid = hs.Http_session.session_id in
              match Codec.decode json with
              | Error msg -> respond_json_error 400 msg
              | Ok incoming ->
                if not (has_requests json) then begin
                  (* Notifications only → dispatch and return 202 *)
                  Dispatch.handle_incoming ~server ~session:hs.session
                    ~send:ignore
                    ~notify:(fun j -> Eio.Stream.add hs.notification_stream (`Event j))
                    ~is_cancelled:(fun () -> false) incoming;
                  let extra_headers = Http.Header.of_list (session_id_header sid) in
                  `Response (Cohttp_eio.Server.respond_string
                    ~status:`Accepted ~headers:extra_headers ~body:"" ())
                end else if not (wants_sse headers) then begin
                  (* JSON response — collect all responses for batch *)
                  let responses = ref [] in
                  Dispatch.handle_incoming ~server ~session:hs.session
                    ~send:(fun j -> responses := j :: !responses)
                    ~notify:(fun j -> Eio.Stream.add hs.notification_stream (`Event j))
                    ~is_cancelled:(fun () -> false) incoming;
                  let body = match List.rev !responses with
                    | [] -> "{}"
                    | [x] -> Yojson.Safe.to_string x
                    | xs -> Yojson.Safe.to_string (Codec.encode_batch xs) in
                  let resp_headers = Http.Header.of_list (
                    ("Content-Type", "application/json") :: session_id_header sid) in
                  `Response (Cohttp_eio.Server.respond_string
                    ~status:`OK ~headers:resp_headers ~body ())
                end else begin
                  (* SSE response *)
                  let resp_headers = Sse.sse_headers
                    ~extra:(session_id_header sid) () in
                  let response = Http.Response.make ~status:`OK ~headers:resp_headers () in
                  let stream_id = Printf.sprintf "post-%s" (Http_session.next_event_id hs) in
                  `Expert (response, fun _ic oc ->
                    Dispatch.handle_incoming ~server ~session:hs.session
                      ~send:(fun j ->
                        let event_id = Http_session.next_event_id hs in
                        let data = Yojson.Safe.to_string j in
                        Sse.write_event oc ~id:event_id ~data;
                        Resume.store hs.resume ~stream_id ~event_id ~data)
                      ~notify:(fun j -> Eio.Stream.add hs.notification_stream (`Event j))
                      ~is_cancelled:(fun () -> false) incoming)
                end

let handle_get ~(store : Session_store.t) ~clock ~allowed_origins request =
  let headers = Http.Request.headers request in
  match Origin.check headers allowed_origins with
  | Error msg -> respond_json_error 403 msg
  | Ok () ->
    match get_session_id headers with
    | None -> respond_json_error 400 "missing Mcp-Session-Id"
    | Some sid ->
      match Session_store.find store sid with
      | None -> respond_json_error 404 "session not found"
      | Some hs ->
        let resp_headers = Sse.sse_headers ~extra:(session_id_header sid) () in
        let response = Http.Response.make ~status:`OK ~headers:resp_headers () in
        let stream_id = Printf.sprintf "get-%s" (Http_session.next_event_id hs) in
        `Expert (response, fun _ic oc ->
          (* Replay from Last-Event-ID if present *)
          let last_event_id = Http.Header.get headers "last-event-id" in
          (match last_event_id with
           | Some from_id ->
             let entries = Resume.replay hs.resume ~stream_id ~from_id in
             List.iter (fun (entry : Resume.entry) ->
               Sse.write_event oc ~id:entry.event_id ~data:entry.data
             ) entries
           | None -> ());
          (* Stream notifications *)
          let keepalive_interval = 30.0 in
          let rec loop () =
            match Eio.Time.with_timeout clock keepalive_interval (fun () ->
              Ok (Eio.Stream.take hs.notification_stream)
            ) with
            | Ok (`Event j) ->
              let event_id = Http_session.next_event_id hs in
              let data = Yojson.Safe.to_string j in
              (try
                Sse.write_event oc ~id:event_id ~data;
                Resume.store hs.resume ~stream_id ~event_id ~data;
                loop ()
               with _ -> ()) (* client disconnect *)
            | Ok `Close -> ()
            | Error `Timeout ->
              (try Sse.write_comment oc "keepalive"; loop ()
               with _ -> ()) (* client disconnect *)
          in
          loop ())

let handle_delete ~(store : Session_store.t) ~allowed_origins request =
  let headers = Http.Request.headers request in
  match Origin.check headers allowed_origins with
  | Error msg -> respond_json_error 403 msg
  | Ok () ->
    match get_session_id headers with
    | None -> respond_json_error 400 "missing Mcp-Session-Id"
    | Some sid ->
      match Session_store.find store sid with
      | None -> respond_json_error 404 "session not found"
      | Some hs ->
        Eio.Stream.add hs.notification_stream `Close;
        Session_store.remove store sid;
        `Response (Cohttp_eio.Server.respond_string ~status:`OK ~body:"" ())

let handle_options () =
  let headers = Http.Header.of_list [
    ("Allow", "GET, POST, DELETE");
    ("Access-Control-Allow-Methods", "GET, POST, DELETE");
    ("Access-Control-Allow-Headers", "Content-Type, Accept, Mcp-Session-Id, Last-Event-ID");
  ] in
  `Response (Cohttp_eio.Server.respond_string ~status:`OK ~headers ~body:"" ())

let handle ~(server : Server.t) ~(store : Session_store.t) ~clock
    ~(allowed_origins : string list) _conn request body =
  let path = Http.Request.resource request in
  let meth = Http.Request.meth request in
  if path <> "/mcp" then
    respond_json_error 404 "not found"
  else
    match meth with
    | `POST ->
      let body_str = Eio.Buf_read.(of_flow ~max_size:(10*1024*1024) body |> take_all) in
      handle_post ~server ~store ~clock ~allowed_origins request body_str
    | `GET ->
      handle_get ~store ~clock ~allowed_origins request
    | `DELETE ->
      handle_delete ~store ~allowed_origins request
    | `OPTIONS ->
      handle_options ()
    | _ ->
      let headers = Http.Header.of_list [("Allow", "GET, POST, DELETE")] in
      `Response (Cohttp_eio.Server.respond_string
        ~status:`Method_not_allowed ~headers ~body:(json_error_body 405 "method not allowed") ())
