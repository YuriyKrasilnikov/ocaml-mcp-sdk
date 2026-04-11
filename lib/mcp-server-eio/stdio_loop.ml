open Mcp_protocol

let default_timeout = 30.0

let run ~sw ~server ~clock ~recv ~send () =
  let session = Session.create () in
  let notify json = ignore (send json) in

  let handle_request_in_fiber id incoming =
    Eio.Fiber.fork ~sw (fun () ->
      Eio.Cancel.sub (fun cancel_ctx ->
        Cancel.register session.cancel id cancel_ctx;
        let is_cancelled () = Eio.Cancel.get_error cancel_ctx <> None in
        let send_fn json = ignore (send json) in
        (match Eio.Time.with_timeout clock default_timeout (fun () ->
          Dispatch.handle_incoming ~server ~session
            ~send:send_fn ~notify ~is_cancelled incoming;
          Ok ()
        ) with
        | Ok () -> Cancel.unregister session.cancel id
        | Error `Timeout ->
          ignore (send (Codec.encode_error id
            (Error.make ~code:(-32000) ~message:"request timeout" ())));
          Cancel.unregister session.cancel id
        | exception Eio.Cancel.Cancelled _ ->
          Cancel.unregister session.cancel id)
      )
    ) in

  let classify_json json =
    match Codec.decode json with
    | Error e -> `Error e
    | Ok (Message.Request (id, _) as incoming) -> `Request (id, incoming)
    | Ok (Message.Notification (Message.Cancelled params)) ->
      `Cancel (params.request_id, params.reason)
    | Ok (Message.Notification _ as incoming) -> `Notification incoming
    | Ok (Message.Batch _ as incoming) -> `Batch incoming
    | Ok (Message.Response _) -> `Ignore in

  let rec recv_loop () =
    match recv () with
    | Transport.Closed -> ()
    | Transport.Parse_error _ ->
      ignore (send (Codec.encode_error_no_id (Error.parse_error "invalid JSON")));
      recv_loop ()
    | Transport.Message json ->
      (match classify_json json with
       | `Request (id, incoming) ->
         handle_request_in_fiber id incoming; recv_loop ()
       | `Cancel (id, reason) ->
         Cancel.cancel session.cancel id reason; recv_loop ()
       | `Notification incoming ->
         let send_fn json = ignore (send json) in
         Dispatch.handle_incoming ~server ~session
           ~send:send_fn ~notify ~is_cancelled:(fun () -> false) incoming;
         recv_loop ()
       | `Batch incoming ->
         let send_fn json = ignore (send json) in
         Dispatch.handle_incoming ~server ~session
           ~send:send_fn ~notify ~is_cancelled:(fun () -> false) incoming;
         recv_loop ()
       | `Error e ->
         ignore (send (Codec.encode_error_no_id (Error.parse_error e)));
         recv_loop ()
       | `Ignore -> recv_loop ())
  in
  recv_loop ()
