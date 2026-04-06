(** Bidirectional communication with the MCP client.

    Abstract interface for sending requests to the client
    (sampling/createMessage, roots/list). Transport layer provides
    the implementation. Stdio transport does not support Peer
    (returns None). HTTP transport implements via SSE + Promises. *)

open Mcp_protocol

type t = {
  create_message : Id.t -> Sampling_params.t -> Sampling_result.t option;
  list_roots : Id.t -> Root.t list option;
}
