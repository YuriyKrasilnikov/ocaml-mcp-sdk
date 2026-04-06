(** Convenience functions for sending server-to-client notifications.

    Each function takes a [notify] callback and sends the appropriate
    JSON-RPC notification. *)

open Mcp_protocol

let resources_list_changed ~notify =
  notify (Codec.encode_notification "notifications/resources/list_changed" None)

let tools_list_changed ~notify =
  notify (Codec.encode_notification "notifications/tools/list_changed" None)

let prompts_list_changed ~notify =
  notify (Codec.encode_notification "notifications/prompts/list_changed" None)
