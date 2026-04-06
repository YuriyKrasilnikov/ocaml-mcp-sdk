(** JSON-RPC 2.0 codec for MCP messages.

    Decodes incoming client messages into typed requests and notifications.
    Encodes outgoing server responses, requests, and notifications.
    Covers all methods in the MCP specification 2025-03-26. *)

open Ppx_yojson_conv_lib.Yojson_conv.Primitives

type json = Yojson.Safe.t

let yojson_of_json (x : json) : Yojson.Safe.t = x
let json_of_yojson (x : Yojson.Safe.t) : json = x

(* ── Params types ────────────────────────────────────────────── *)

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

(* ── Decoded message types ───────────────────────────────────── *)

(** Client → server request methods. *)
type request_method =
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
type message =
  | Request of Id.t * request_method
  | Notification of notification
  | Response of Id.t * json

(* ── Decode helpers ──────────────────────────────────────────── *)

let get_string key fields =
  match List.assoc_opt key fields with
  | Some (`String s) -> Some s
  | _ -> None

let get_id fields =
  match List.assoc_opt "id" fields with
  | Some (`Int i) -> Some (Id.Int i)
  | Some (`String s) -> Some (Id.String s)
  | _ -> None

let parse_cursor_params = function
  | Some p -> Some (cursor_params_of_yojson p)
  | None -> None

(** Decode a JSON value into a typed MCP message. *)
let decode (json : Yojson.Safe.t) : (message, string) result =
  let decode_inner json =
    match json with
    | `Assoc fields ->
      (match get_string "jsonrpc" fields with
       | Some "2.0" -> ()
       | _ -> failwith "missing or invalid jsonrpc field");
      let method_ = get_string "method" fields in
      let id = get_id fields in
      let params = List.assoc_opt "params" fields in
      (match id, method_ with
       | Some id, Some "initialize" ->
         let p = match params with
           | Some p -> initialize_params_of_yojson p
           | None -> failwith "initialize requires params"
         in
         Ok (Request (id, Initialize p))
       | Some id, Some "ping" ->
         Ok (Request (id, Ping))
       | Some id, Some "tools/list" ->
         Ok (Request (id, Tools_list (parse_cursor_params params)))
       | Some id, Some "tools/call" ->
         let p = match params with
           | Some p -> tools_call_params_of_yojson p
           | None -> failwith "tools/call requires params"
         in
         Ok (Request (id, Tools_call p))
       | Some id, Some "resources/list" ->
         Ok (Request (id, Resources_list (parse_cursor_params params)))
       | Some id, Some "resources/read" ->
         let p = match params with
           | Some p -> resources_read_params_of_yojson p
           | None -> failwith "resources/read requires params"
         in
         Ok (Request (id, Resources_read p))
       | Some id, Some "resources/templates/list" ->
         Ok (Request (id, Resources_templates_list (parse_cursor_params params)))
       | Some id, Some "resources/subscribe" ->
         let p = match params with
           | Some p -> subscribe_params_of_yojson p
           | None -> failwith "resources/subscribe requires params"
         in
         Ok (Request (id, Resources_subscribe p))
       | Some id, Some "resources/unsubscribe" ->
         let p = match params with
           | Some p -> subscribe_params_of_yojson p
           | None -> failwith "resources/unsubscribe requires params"
         in
         Ok (Request (id, Resources_unsubscribe p))
       | Some id, Some "prompts/list" ->
         Ok (Request (id, Prompts_list (parse_cursor_params params)))
       | Some id, Some "prompts/get" ->
         let p = match params with
           | Some p -> prompts_get_params_of_yojson p
           | None -> failwith "prompts/get requires params"
         in
         Ok (Request (id, Prompts_get p))
       | Some id, Some "completion/complete" ->
         let p = match params with
           | Some p -> complete_params_of_yojson p
           | None -> failwith "completion/complete requires params"
         in
         Ok (Request (id, Completion_complete p))
       | Some id, Some "logging/setLevel" ->
         let p = match params with
           | Some p -> set_level_params_of_yojson p
           | None -> failwith "logging/setLevel requires params"
         in
         Ok (Request (id, Logging_set_level p))
       | Some id, Some m ->
         Ok (Request (id, Unknown m))
       | None, Some "notifications/initialized" ->
         Ok (Notification Initialized)
       | None, Some "notifications/cancelled" ->
         (try
            match params with
            | Some p -> Ok (Notification (Cancelled (cancelled_params_of_yojson p)))
            | None -> Ok (Notification (Unknown_notification "notifications/cancelled"))
          with _ -> Ok (Notification (Unknown_notification "notifications/cancelled")))
       | None, Some "notifications/progress" ->
         (match params with
          | Some p -> Ok (Notification (Progress p))
          | None -> Ok (Notification (Unknown_notification "notifications/progress")))
       | None, Some "notifications/roots/list_changed" ->
         Ok (Notification Roots_list_changed)
       | None, Some m ->
         Ok (Notification (Unknown_notification m))
       | None, None -> Error "missing method"
       | Some id, None ->
         (* Response: id + result/error, no method *)
         let result = List.assoc_opt "result" fields in
         let error = List.assoc_opt "error" fields in
         (match result, error with
          | Some r, _ -> Ok (Response (id, r))
          | None, Some e -> Ok (Response (id, e))
          | None, None -> Error "response without result or error"))
    | _ -> Error "message must be JSON object"
  in
  try decode_inner json
  with exn -> Error (Printexc.to_string exn)

(* ── Encode: responses ───────────────────────────────────────── *)

(** Encode a successful response. *)
let encode_result (id : Id.t) (result : Yojson.Safe.t) : Yojson.Safe.t =
  `Assoc [
    ("jsonrpc", `String "2.0");
    ("id", Id.yojson_of_t id);
    ("result", result);
  ]

(** Encode an error response. *)
let encode_error (id : Id.t) (error : Error.t) : Yojson.Safe.t =
  `Assoc [
    ("jsonrpc", `String "2.0");
    ("id", Id.yojson_of_t id);
    ("error", Error.yojson_of_t error);
  ]

(* ── Encode: server → client requests ────────────────────────── *)

(** Encode a server-to-client request (sampling/createMessage, roots/list). *)
let encode_request (id : Id.t) (method_ : string) (params : Yojson.Safe.t) : Yojson.Safe.t =
  `Assoc [
    ("jsonrpc", `String "2.0");
    ("id", Id.yojson_of_t id);
    ("method", `String method_);
    ("params", params);
  ]

(* ── Encode: server → client notifications ───────────────────── *)

(** Encode a server-to-client notification. *)
let encode_notification (method_ : string) (params : Yojson.Safe.t option) : Yojson.Safe.t =
  let fields = [("jsonrpc", `String "2.0"); ("method", `String method_)] in
  let fields = match params with Some p -> fields @ [("params", p)] | None -> fields in
  `Assoc fields
