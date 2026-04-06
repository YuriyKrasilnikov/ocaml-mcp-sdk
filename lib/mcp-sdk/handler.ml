(** Handler type definitions for MCP server capabilities.

    All handlers receive [notify] for sending notifications and
    [peer] for server-to-client requests (sampling, roots).
    [peer] is [None] for stdio transport and [Some] for HTTP
    transport after initialization. *)

open Mcp_protocol

type notify = Yojson.Safe.t -> unit

type tool_handler =
  notify -> Peer.t option -> Yojson.Safe.t option -> (Content.t list, string) result

type resource_list_handler =
  notify -> Peer.t option -> string option -> Resource.t list * string option

type resource_read_handler =
  notify -> Peer.t option -> string -> (Resource_contents.t list, string) result

type resource_templates_handler =
  notify -> Peer.t option -> string option -> Resource_template.t list * string option

type resource_subscribe_handler =
  notify -> Peer.t option -> string -> unit

type resource_unsubscribe_handler =
  notify -> Peer.t option -> string -> unit

type prompt_list_handler =
  notify -> Peer.t option -> string option -> Prompt.t list * string option

type prompt_get_handler =
  notify -> Peer.t option -> string -> Yojson.Safe.t option -> (Prompt_get_result.t, string) result

type completion_handler =
  notify -> Peer.t option -> Completion_ref.t -> Completion_arg.t -> Completion_result.t

type logging_set_level_handler =
  notify -> Peer.t option -> Logging_level.t -> unit
