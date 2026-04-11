open Mcp_protocol

type tool_handler =
  Context.t -> Yojson.Safe.t option -> (Content.t list, string) result

type resource_list_handler =
  Context.t -> string option -> Resource.t list * string option

type resource_read_handler =
  Context.t -> string -> (Resource_contents.t list, string) result

type resource_templates_handler =
  Context.t -> string option -> Resource_template.t list * string option

type resource_subscribe_handler =
  Context.t -> string -> unit

type resource_unsubscribe_handler =
  Context.t -> string -> unit

type prompt_list_handler =
  Context.t -> string option -> Prompt.t list * string option

type prompt_get_handler =
  Context.t -> string -> Yojson.Safe.t option -> (Prompt_get_result.t, string) result

type completion_handler =
  Context.t -> Completion_ref.t -> Completion_arg.t -> Completion_result.t

type logging_set_level_handler =
  Context.t -> Logging_level.t -> unit
