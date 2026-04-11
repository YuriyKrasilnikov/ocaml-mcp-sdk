open Mcp_protocol

type state = Created | Initializing | Initialized | Closed

type t = {
  mutable state : state;
  supported_versions : string list;
}

let create ?(supported_versions = ["2025-03-26"]) () =
  { state = Created; supported_versions }

let state t = t.state

let negotiate_version ~requested ~supported =
  if List.mem requested supported then requested
  else List.hd supported

let on_initialize t (params : Message.initialize_params) =
  match t.state with
  | Created ->
    t.state <- Initializing;
    Ok (negotiate_version ~requested:params.protocol_version ~supported:t.supported_versions)
  | Initializing | Initialized ->
    Error (Error.invalid_request "already initialized")
  | Closed ->
    Error (Error.invalid_request "connection closed")

let on_initialized t =
  match t.state with
  | Initializing -> t.state <- Initialized; Ok ()
  | Initialized -> Ok ()
  | Created -> Error (Error.invalid_request "not initializing")
  | Closed -> Error (Error.invalid_request "connection closed")

let method_of_request = function
  | Message.Initialize _ -> "initialize" | Ping -> "ping"
  | Tools_list _ -> "tools/list" | Tools_call _ -> "tools/call"
  | Resources_list _ -> "resources/list" | Resources_read _ -> "resources/read"
  | Resources_templates_list _ -> "resources/templates/list"
  | Resources_subscribe _ -> "resources/subscribe" | Resources_unsubscribe _ -> "resources/unsubscribe"
  | Prompts_list _ -> "prompts/list" | Prompts_get _ -> "prompts/get"
  | Completion_complete _ -> "completion/complete" | Logging_set_level _ -> "logging/setLevel"
  | Unknown m -> m

let is_allowed_method state method_name =
  match state with
  | Created -> method_name = "initialize"
  | Initializing -> method_name = "ping" || method_name = "logging/setLevel"
  | Initialized -> method_name <> "initialize"
  | Closed -> false

let check_request t request =
  let m = method_of_request request in
  if is_allowed_method t.state m then Ok ()
  else
    let s = match t.state with Created -> "created" | Initializing -> "initializing"
      | Initialized -> "initialized" | Closed -> "closed" in
    Error (Error.invalid_request (Printf.sprintf "%s not allowed in %s state" m s))
