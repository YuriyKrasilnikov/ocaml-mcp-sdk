open Mcp_protocol

type route =
  | Initialize of Message.initialize_params
  | Ping
  | Tool_call of Tool_def.t * Yojson.Safe.t option * Yojson.Safe.t option
  | Tool_list of string option
  | Resource_list of string option
  | Resource_read of string
  | Resource_templates_list of string option
  | Resource_subscribe of string
  | Resource_unsubscribe of string
  | Prompt_list of string option
  | Prompt_get of string * Yojson.Safe.t option
  | Completion of Completion_ref.t * Completion_arg.t
  | Logging_set_level of Logging_level.t

let route (server : Server.t) (request : Message.request)
    : (route, Error.t) result =
  match request with
  | Initialize params -> Ok (Initialize params)
  | Ping -> Ok Ping
  | Tools_list cursor ->
    let c = match cursor with Some cp -> cp.Message.cursor | None -> None in
    if server.tools = [] then Error (Error.method_not_found "tools not configured")
    else Ok (Tool_list c)
  | Tools_call params ->
    if params.name = "" then
      Error (Error.invalid_params "tool name must not be empty")
    else
      (match Server.find_tool server params.name with
       | None -> Error (Error.invalid_params (Printf.sprintf "tool not found: %s" params.name))
       | Some tool_def ->
         match Validate.validate_tool_args ~compiled_schema:tool_def.Tool_def.compiled_schema params.arguments with
         | Error e -> Error e
         | Ok args -> Ok (Tool_call (tool_def, args, params._meta)))
  | Resources_list cursor ->
    let c = match cursor with Some cp -> cp.Message.cursor | None -> None in
    (match server.resource_list with
     | None -> Error (Error.method_not_found "resources not configured")
     | Some _ -> Ok (Resource_list c))
  | Resources_read params ->
    (match server.resource_read with
     | None -> Error (Error.method_not_found "resources/read not configured")
     | Some _ ->
       match Validate.validate_uri params.uri with
       | Error e -> Error e
       | Ok uri -> Ok (Resource_read uri))
  | Resources_templates_list cursor ->
    let c = match cursor with Some cp -> cp.Message.cursor | None -> None in
    (match server.resource_templates with
     | None -> Error (Error.method_not_found "resource templates not configured")
     | Some _ -> Ok (Resource_templates_list c))
  | Resources_subscribe params ->
    (match server.resource_subscribe with
     | None -> Error (Error.method_not_found "resource subscribe not configured")
     | Some _ -> Ok (Resource_subscribe params.uri))
  | Resources_unsubscribe params ->
    (match server.resource_unsubscribe with
     | None -> Error (Error.method_not_found "resource unsubscribe not configured")
     | Some _ -> Ok (Resource_unsubscribe params.uri))
  | Prompts_list cursor ->
    let c = match cursor with Some cp -> cp.Message.cursor | None -> None in
    (match server.prompt_list with
     | None -> Error (Error.method_not_found "prompts not configured")
     | Some _ -> Ok (Prompt_list c))
  | Prompts_get params ->
    (match server.prompt_get with
     | None -> Error (Error.method_not_found "prompts/get not configured")
     | Some _ ->
       let declared = match server.prompt_list with
         | None -> None
         | Some list_handler ->
           let dummy_ctx = Context.create ~request_id:(Id.Int 0)
             ~send_notification:ignore ~is_cancelled:(fun () -> false) () in
           let (prompts, _) = list_handler dummy_ctx None in
           let prompt = List.find_opt (fun (p : Prompt.t) -> p.name = params.name) prompts in
           (match prompt with Some p -> p.arguments | None -> None) in
       match Validate.validate_prompt_args ~declared params.arguments with
       | Error e -> Error e
       | Ok args -> Ok (Prompt_get (params.name, args)))
  | Completion_complete params ->
    (match server.completion with
     | None -> Error (Error.method_not_found "completion not configured")
     | Some _ ->
       match Validate.validate_completion_ref params.ref_ with
       | Error e -> Error e
       | Ok ref_val ->
         let arg = Completion_arg.t_of_yojson params.argument in
         Ok (Completion (ref_val, arg)))
  | Logging_set_level params ->
    (match Validate.validate_log_level params.level with
     | Error e -> Error e
     | Ok level -> Ok (Logging_set_level level))
  | Unknown method_name ->
    Error (Error.method_not_found (Printf.sprintf "unknown method: %s" method_name))
