(** Typed MCP messages with batch support.

    Defines the ADT for incoming MCP messages: requests, notifications,
    responses, and JSON-RPC batches. Param types for each method. *)

open Ppx_yojson_conv_lib.Yojson_conv.Primitives

type json = Yojson.Safe.t

let yojson_of_json (x : json) : Yojson.Safe.t = x
let json_of_yojson (x : Yojson.Safe.t) : json = x

(* ── Param types ─────────────────────────────────────────────── *)

type client_info = {
  name : string;
  version : string;
} [@@deriving yojson]

type initialize_params = {
  protocol_version : string; [@key "protocolVersion"]
  capabilities : json;
  client_info : client_info; [@key "clientInfo"]
} [@@deriving yojson] [@@yojson.allow_extra_fields]

type tools_call_params = {
  name : string;
  arguments : json option; [@yojson.option]
  _meta : json option; [@yojson.option] [@key "_meta"]
} [@@deriving yojson] [@@yojson.allow_extra_fields]

type resources_read_params = {
  uri : string;
} [@@deriving yojson] [@@yojson.allow_extra_fields]

type prompts_get_params = {
  name : string;
  arguments : json option; [@yojson.option]
} [@@deriving yojson] [@@yojson.allow_extra_fields]

type subscribe_params = {
  uri : string;
} [@@deriving yojson] [@@yojson.allow_extra_fields]

type complete_params = {
  ref_ : json; [@key "ref"]
  argument : json;
} [@@deriving yojson] [@@yojson.allow_extra_fields]

type set_level_params = {
  level : string;
} [@@deriving yojson] [@@yojson.allow_extra_fields]

type cancelled_params = {
  request_id : Id.t; [@key "requestId"]
  reason : string option; [@yojson.option]
} [@@deriving yojson] [@@yojson.allow_extra_fields]

type cursor_params = {
  cursor : string option; [@yojson.option]
} [@@deriving yojson] [@@yojson.allow_extra_fields]

(* ── Message ADT ─────────────────────────────────────────────── *)

(** Client → server request methods. *)
type request =
  | Initialize of initialize_params
  | Ping
  | Tools_list of cursor_params option
  | Tools_call of tools_call_params
  | Resources_list of cursor_params option
  | Resources_read of resources_read_params
  | Resources_templates_list of cursor_params option
  | Resources_subscribe of subscribe_params
  | Resources_unsubscribe of subscribe_params
  | Prompts_list of cursor_params option
  | Prompts_get of prompts_get_params
  | Completion_complete of complete_params
  | Logging_set_level of set_level_params
  | Unknown of string

(** Client → server notifications. *)
type notification =
  | Initialized
  | Cancelled of cancelled_params
  | Progress of json
  | Roots_list_changed
  | Unknown_notification of string

(** A decoded MCP message. *)
type incoming =
  | Request of Id.t * request
  | Notification of notification
  | Response of Id.t * json
  | Batch of incoming list

(** An outgoing MCP message. *)
type outgoing =
  | Result of Id.t * json
  | Error_response of Id.t * json
  | Error_no_id of json
  | Server_request of Id.t * string * json
  | Server_notification of string * json option
  | Batch_response of json list
