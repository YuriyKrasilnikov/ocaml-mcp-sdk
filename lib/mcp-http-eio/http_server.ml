(** Cohttp_eio server wrapper for MCP HTTP transport. *)

let make ~(server : Mcp_server_eio.Server.t) ~clock ~(allowed_origins : string list) =
  let store = Session_store.create () in
  Cohttp_eio.Server.make_response_action
    ~callback:(fun conn request body ->
      Http_handler.handle ~server ~store ~clock ~allowed_origins conn request body)
    ()
