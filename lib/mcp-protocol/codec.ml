(** JSON-RPC 2.0 codec for MCP messages.

    Decodes incoming JSON into typed [Message.incoming].
    Encodes outgoing server responses, requests, and notifications.
    Supports JSON-RPC batches per MCP specification 2025-03-26.

    Key spec requirements:
    - M-BP-04: ID MUST NOT be null
    - M-BP-11: MUST support receiving JSON-RPC batches
    - M-LC-03: Initialize MUST NOT be part of a batch *)

(* ── Decode helpers ──────────────────────────────────────────── *)

let get_string key fields =
  match List.assoc_opt key fields with
  | Some (`String s) -> Some s
  | _ -> None

let parse_cursor_params = function
  | Some p -> Some (Message.cursor_params_of_yojson p)
  | None -> None

(** Decode a single JSON-RPC message (not batch). *)
let decode_single (json : Yojson.Safe.t) : (Message.incoming, string) result =
  try
    match json with
    | `Assoc fields ->
      (match get_string "jsonrpc" fields with
       | Some "2.0" -> ()
       | _ -> failwith "missing or invalid jsonrpc field");
      let method_ = get_string "method" fields in
      let params = List.assoc_opt "params" fields in
      let id_val =
        match List.assoc_opt "id" fields with
        | Some (`Int i) -> `Id (Id.Int i)
        | Some (`String s) -> `Id (Id.String s)
        | Some `Null -> `Null_id
        | _ -> `No_id
      in
      (match id_val with
       | `Null_id -> Error "ID MUST NOT be null (M-BP-04)"
       | `Id id ->
         (match method_ with
          | Some "initialize" ->
            let p = match params with
              | Some p -> Message.initialize_params_of_yojson p
              | None -> failwith "initialize requires params"
            in
            Ok (Message.Request (id, Initialize p))
          | Some "ping" ->
            Ok (Request (id, Ping))
          | Some "tools/list" ->
            Ok (Request (id, Tools_list (parse_cursor_params params)))
          | Some "tools/call" ->
            let p = match params with
              | Some p -> Message.tools_call_params_of_yojson p
              | None -> failwith "tools/call requires params"
            in
            Ok (Request (id, Tools_call p))
          | Some "resources/list" ->
            Ok (Request (id, Resources_list (parse_cursor_params params)))
          | Some "resources/read" ->
            let p = match params with
              | Some p -> Message.resources_read_params_of_yojson p
              | None -> failwith "resources/read requires params"
            in
            Ok (Request (id, Resources_read p))
          | Some "resources/templates/list" ->
            Ok (Request (id, Resources_templates_list (parse_cursor_params params)))
          | Some "resources/subscribe" ->
            let p = match params with
              | Some p -> Message.subscribe_params_of_yojson p
              | None -> failwith "resources/subscribe requires params"
            in
            Ok (Request (id, Resources_subscribe p))
          | Some "resources/unsubscribe" ->
            let p = match params with
              | Some p -> Message.subscribe_params_of_yojson p
              | None -> failwith "resources/unsubscribe requires params"
            in
            Ok (Request (id, Resources_unsubscribe p))
          | Some "prompts/list" ->
            Ok (Request (id, Prompts_list (parse_cursor_params params)))
          | Some "prompts/get" ->
            let p = match params with
              | Some p -> Message.prompts_get_params_of_yojson p
              | None -> failwith "prompts/get requires params"
            in
            Ok (Request (id, Prompts_get p))
          | Some "completion/complete" ->
            let p = match params with
              | Some p -> Message.complete_params_of_yojson p
              | None -> failwith "completion/complete requires params"
            in
            Ok (Request (id, Completion_complete p))
          | Some "logging/setLevel" ->
            let p = match params with
              | Some p -> Message.set_level_params_of_yojson p
              | None -> failwith "logging/setLevel requires params"
            in
            Ok (Request (id, Logging_set_level p))
          | Some m ->
            Ok (Request (id, Unknown m))
          | None ->
            let result = List.assoc_opt "result" fields in
            let error = List.assoc_opt "error" fields in
            (match result, error with
             | Some r, _ -> Ok (Response (id, r))
             | None, Some e -> Ok (Response (id, e))
             | None, None -> Error "response without result or error"))
       | `No_id ->
         (match method_ with
          | Some "notifications/initialized" ->
            Ok (Notification Initialized)
          | Some "notifications/cancelled" ->
            (match params with
             | Some p ->
               (try Ok (Notification (Cancelled (Message.cancelled_params_of_yojson p)))
                with _ -> Ok (Notification (Unknown_notification "notifications/cancelled")))
             | None -> Ok (Notification (Unknown_notification "notifications/cancelled")))
          | Some "notifications/progress" ->
            (match params with
             | Some p -> Ok (Notification (Progress p))
             | None -> Ok (Notification (Unknown_notification "notifications/progress")))
          | Some "notifications/roots/list_changed" ->
            Ok (Notification Roots_list_changed)
          | Some m ->
            Ok (Notification (Unknown_notification m))
          | None -> Error "missing method"))
    | _ -> Error "message must be JSON object"
  with exn -> Error (Printexc.to_string exn)

(** Check if a JSON value is an initialize request. *)
let is_initialize_json json =
  match json with
  | `Assoc fields ->
    (match List.assoc_opt "method" fields with
     | Some (`String "initialize") -> true
     | _ -> false)
  | _ -> false

(** Decode a JSON value into a typed MCP message.
    Handles both single messages and JSON-RPC batches. *)
let decode (json : Yojson.Safe.t) : (Message.incoming, string) result =
  match json with
  | `List [] -> Error "empty batch"
  | `List items ->
    if List.exists is_initialize_json items then
      Error "initialize MUST NOT be part of a batch (M-LC-03)"
    else begin
      let results = List.map decode_single items in
      let errors = List.filter_map (function Error e -> Some e | Ok _ -> None) results in
      if errors <> [] then
        Error (String.concat "; " errors)
      else
        let messages = List.filter_map (function Ok m -> Some m | Error _ -> None) results in
        Ok (Batch messages)
    end
  | _ -> decode_single json

(* ── Encode ──────────────────────────────────────────────────── *)

let encode_result (id : Id.t) (result : Yojson.Safe.t) : Yojson.Safe.t =
  `Assoc [
    ("jsonrpc", `String "2.0");
    ("id", Id.yojson_of_t id);
    ("result", result);
  ]

let encode_error (id : Id.t) (error : Error.t) : Yojson.Safe.t =
  `Assoc [
    ("jsonrpc", `String "2.0");
    ("id", Id.yojson_of_t id);
    ("error", Error.yojson_of_t error);
  ]

let encode_error_no_id (error : Error.t) : Yojson.Safe.t =
  `Assoc [
    ("jsonrpc", `String "2.0");
    ("id", `Null);
    ("error", Error.yojson_of_t error);
  ]

let encode_request (id : Id.t) (method_ : string) (params : Yojson.Safe.t) : Yojson.Safe.t =
  `Assoc [
    ("jsonrpc", `String "2.0");
    ("id", Id.yojson_of_t id);
    ("method", `String method_);
    ("params", params);
  ]

let encode_notification (method_ : string) (params : Yojson.Safe.t option) : Yojson.Safe.t =
  let fields = [("jsonrpc", `String "2.0"); ("method", `String method_)] in
  let fields = match params with Some p -> fields @ [("params", p)] | None -> fields in
  `Assoc fields

let encode_batch (responses : Yojson.Safe.t list) : Yojson.Safe.t =
  `List responses
