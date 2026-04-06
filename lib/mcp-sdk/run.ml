(** Server message loop with lifecycle state machine.

    Tracks initialization state: before [notifications/initialized],
    only [ping] and [logging/setLevel] are allowed. After initialized,
    all methods are dispatched normally. Stdio transport does not
    support Peer (peer = None). *)

open Mcp_protocol

type state = Initializing | Initialized

let is_always_allowed = function
  | Codec.Ping -> true
  | Codec.Logging_set_level _ -> true
  | Codec.Initialize _ -> true
  | _ -> false

let run ~server ~read ~write () =
  let state = ref Initializing in
  let notify = fun (_ : Yojson.Safe.t) -> () in
  let peer = None in
  let send json =
    match write json with Ok () -> true | Error _ -> false
  in
  let rec loop () =
    match read () with
    | Mcp_transport.Transport.Closed -> ()
    | Mcp_transport.Transport.Parse_error _msg ->
      let err = Error.parse_error "Invalid JSON" in
      if send (Codec.encode_error Id.Null err) then loop ()
    | Mcp_transport.Transport.Message json ->
      let continue = match Codec.decode json with
        | Error msg ->
          send (Codec.encode_error Id.Null (Error.invalid_request msg))
        | Ok (Codec.Notification Codec.Initialized) ->
          state := Initialized; true
        | Ok (Codec.Notification _) -> true
        | Ok (Codec.Response _) -> true (* ignore responses in stdio *)
        | Ok (Codec.Request (id, method_)) ->
          if !state = Initializing && not (is_always_allowed method_) then
            send (Codec.encode_error id
              (Error.invalid_request "server not yet initialized"))
          else
            match Dispatch.handle server ~notify ?peer id method_ with
            | Some resp -> send resp
            | None -> true
      in
      if continue then loop ()
  in
  loop ()
