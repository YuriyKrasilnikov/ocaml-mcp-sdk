(** Request dispatcher for MCP servers.

    Routes decoded requests to the appropriate handler. All handlers
    receive [notify] for notifications and optional [peer] for
    server-to-client requests. Returns JSON-RPC responses. *)

open Mcp_protocol

let protocol_version = "2025-03-26"

let handle (server : Server.t) ~notify ?(peer : Peer.t option) (id : Id.t) (method_ : Codec.request_method)
    : Yojson.Safe.t option =
  match method_ with
  | Codec.Initialize _params ->
    let info = Server.info server in
    let caps = Server.capabilities server in
    let result = `Assoc [
      ("protocolVersion", `String protocol_version);
      ("capabilities", Capabilities.yojson_of_t caps);
      ("serverInfo", Server_info.yojson_of_t info);
    ] in
    Some (Codec.encode_result id result)

  | Codec.Ping ->
    Some (Codec.encode_result id (`Assoc []))

  | Codec.Tools_list _cursor ->
    let tools = Server.tools server in
    let tools_json = `List (List.map Tool.yojson_of_t tools) in
    Some (Codec.encode_result id (`Assoc [("tools", tools_json)]))

  | Codec.Tools_call { name; arguments; _ } ->
    (match Server.find_tool server name with
     | None ->
       Some (Codec.encode_error id (Error.invalid_params (Printf.sprintf "Unknown tool: %s" name)))
     | Some tool ->
       let result =
         try match tool.handler notify peer arguments with
           | Ok content -> Call_tool_result.yojson_of_t { content; is_error = false; meta = None }
           | Error msg -> Call_tool_result.yojson_of_t { content = [Content.text msg]; is_error = true; meta = None }
         with exn -> Call_tool_result.yojson_of_t { content = [Content.text (Printexc.to_string exn)]; is_error = true; meta = None }
       in
       Some (Codec.encode_result id result))

  | Codec.Resources_list cursor_params ->
    (match server.resource_list with
     | None -> Some (Codec.encode_error id (Error.method_not_found "resources/list not configured"))
     | Some handler ->
       let cursor = match cursor_params with Some { Codec.cursor; _ } -> cursor | None -> None in
       let (resources, next_cursor) = handler notify peer cursor in
       let fields = [("resources", `List (List.map Resource.yojson_of_t resources))] in
       let fields = match next_cursor with Some c -> ("nextCursor", `String c) :: fields | None -> fields in
       Some (Codec.encode_result id (`Assoc fields)))

  | Codec.Resources_read { uri } ->
    (match server.resource_read with
     | None -> Some (Codec.encode_error id (Error.method_not_found "resources/read not configured"))
     | Some handler ->
       (try match handler notify peer uri with
          | Ok contents -> Some (Codec.encode_result id (`Assoc [("contents", `List (List.map Resource_contents.yojson_of_t contents))]))
          | Error msg -> Some (Codec.encode_error id (Error.invalid_params msg))
        with exn -> Some (Codec.encode_error id (Error.internal_error (Printexc.to_string exn)))))

  | Codec.Resources_templates_list cursor_params ->
    (match server.resource_templates with
     | None -> Some (Codec.encode_error id (Error.method_not_found "resources/templates/list not configured"))
     | Some handler ->
       let cursor = match cursor_params with Some { Codec.cursor; _ } -> cursor | None -> None in
       let (templates, next_cursor) = handler notify peer cursor in
       let fields = [("resourceTemplates", `List (List.map Resource_template.yojson_of_t templates))] in
       let fields = match next_cursor with Some c -> ("nextCursor", `String c) :: fields | None -> fields in
       Some (Codec.encode_result id (`Assoc fields)))

  | Codec.Resources_subscribe { uri } ->
    (match server.resource_subscribe with
     | None -> Some (Codec.encode_error id (Error.method_not_found "resources/subscribe not configured"))
     | Some handler -> handler notify peer uri; Some (Codec.encode_result id (`Assoc [])))

  | Codec.Resources_unsubscribe { uri } ->
    (match server.resource_unsubscribe with
     | None -> Some (Codec.encode_error id (Error.method_not_found "resources/unsubscribe not configured"))
     | Some handler -> handler notify peer uri; Some (Codec.encode_result id (`Assoc [])))

  | Codec.Prompts_list cursor_params ->
    (match server.prompt_list with
     | None -> Some (Codec.encode_error id (Error.method_not_found "prompts/list not configured"))
     | Some handler ->
       let cursor = match cursor_params with Some { Codec.cursor; _ } -> cursor | None -> None in
       let (prompts, next_cursor) = handler notify peer cursor in
       let fields = [("prompts", `List (List.map Prompt.yojson_of_t prompts))] in
       let fields = match next_cursor with Some c -> ("nextCursor", `String c) :: fields | None -> fields in
       Some (Codec.encode_result id (`Assoc fields)))

  | Codec.Prompts_get { name; arguments } ->
    (match server.prompt_get with
     | None -> Some (Codec.encode_error id (Error.method_not_found "prompts/get not configured"))
     | Some handler ->
       (try match handler notify peer name arguments with
          | Ok result -> Some (Codec.encode_result id (Prompt_get_result.yojson_of_t result))
          | Error msg -> Some (Codec.encode_error id (Error.invalid_params msg))
        with exn -> Some (Codec.encode_error id (Error.internal_error (Printexc.to_string exn)))))

  | Codec.Completion_complete { ref_; argument } ->
    (match server.completion with
     | None -> Some (Codec.encode_error id (Error.method_not_found "completion/complete not configured"))
     | Some handler ->
       (try
          let ref_typed = Completion_ref.t_of_yojson ref_ in
          let arg_typed = Completion_arg.t_of_yojson argument in
          let result = handler notify peer ref_typed arg_typed in
          Some (Codec.encode_result id (Completion_result.yojson_of_t result))
        with exn -> Some (Codec.encode_error id (Error.invalid_params (Printexc.to_string exn)))))

  | Codec.Logging_set_level { level } ->
    (match server.logging_set_level with
     | None -> Some (Codec.encode_error id (Error.method_not_found "logging/setLevel not configured"))
     | Some handler ->
       (try
          let level_typed = Logging_level.of_string level in
          handler notify peer level_typed;
          Some (Codec.encode_result id (`Assoc []))
        with exn -> Some (Codec.encode_error id (Error.invalid_params (Printexc.to_string exn)))))

  | Codec.Unknown method_name ->
    Some (Codec.encode_error id (Error.method_not_found (Printf.sprintf "Unknown method: %s" method_name)))
