open Mcp_protocol

let make_context session ~request_id ~progress_token ~notify ~is_cancelled ~meta
    ~(hooks : Server.hooks) =
  let send_notification json =
    match json with
    | `Assoc fields ->
      (match List.assoc_opt "method" fields with
       | Some (`String "notifications/message") ->
         if not (Rate_limit.acquire session.Session.log_rate) then ()
         else
           let log_params = match List.assoc_opt "params" fields with
             | Some (`Assoc p) ->
               let level = match List.assoc_opt "level" p with
                 | Some (`String s) -> (try Logging_level.of_string s with _ -> Logging_level.Debug)
                 | _ -> Logging_level.Debug in
               let logger = match List.assoc_opt "logger" p with
                 | Some (`String s) -> Some s | _ -> None in
               let data = match List.assoc_opt "data" p with
                 | Some d -> d | _ -> `Null in
               { Logging.level; logger; data }
             | _ -> { Logging.level = Logging_level.Debug; logger = None; data = `Null } in
           (match hooks.filter_log log_params with
            | None -> ()
            | Some _ -> notify json)
       | Some (`String "notifications/progress") ->
         if Rate_limit.acquire session.Session.progress_rate then notify json
       | _ -> notify json)
    | _ -> notify json in
  Context.create ~request_id ?progress_token ~send_notification ~is_cancelled ?meta ()

let handle_initialize session ~(server : Server.t) ~send id params =
  match Lifecycle.on_initialize session.Session.lifecycle params with
  | Error e -> send (Codec.encode_error id e)
  | Ok version ->
    let info = Server.info server in
    let caps = Server.capabilities server in
    let result = `Assoc [
      ("protocolVersion", `String version);
      ("capabilities", Capabilities.yojson_of_t caps);
      ("serverInfo", Server_info.yojson_of_t info);
    ] in
    send (Codec.encode_result id result)

let handle_tool_call session ~server ~send ~notify ~is_cancelled id tool_def args meta =
  if not (Rate_limit.acquire session.Session.tool_rate) then
    send (Codec.encode_error id (Error.make ~code:(-32000) ~message:"rate limit exceeded" ()))
  else begin
    let progress_token = match meta with
      | Some (`Assoc fields) ->
        (match List.assoc_opt "progressToken" fields with
         | Some token -> Some (Id.t_of_yojson token) | None -> None)
      | _ -> None in
    let hooks = server.Server.hooks in
    let ctx = make_context session ~request_id:id ~progress_token ~notify ~is_cancelled ~meta ~hooks in
    match hooks.before_tool_call ctx tool_def.Tool_def.info.Tool.name args with
    | Error e -> send (Codec.encode_error id e)
    | Ok () ->
      let raw_result =
        try tool_def.Tool_def.handler ctx args
        with exn -> Error (Printexc.to_string exn) in
      let tool_result = match raw_result with
        | Ok content -> { Call_tool_result.content; is_error = false; meta = None }
        | Error msg -> { Call_tool_result.content = [Content.text msg]; is_error = true; meta = None } in
      let final_result = hooks.after_tool_call ctx tool_result in
      send (Codec.encode_result id (Call_tool_result.yojson_of_t final_result))
  end

let handle_request session ~(server : Server.t) ~send ~notify ~is_cancelled id route =
  let hooks = server.hooks in
  let ctx () = make_context session ~request_id:id ~progress_token:None ~notify ~is_cancelled ~meta:None ~hooks in
  match route with
  | Router.Initialize params -> handle_initialize session ~server ~send id params
  | Router.Ping -> send (Codec.encode_result id (`Assoc []))
  | Router.Tool_call (tool_def, args, meta) ->
    handle_tool_call session ~server ~send ~notify ~is_cancelled id tool_def args meta
  | Router.Tool_list _cursor ->
    let tools = Server.tools server in
    send (Codec.encode_result id (`Assoc [("tools", `List (List.map Tool.yojson_of_t tools))]))
  | Router.Resource_list cursor ->
    (match server.resource_list with
     | Some handler ->
       let (resources, next_cursor) = handler (ctx ()) cursor in
       let fields = [("resources", `List (List.map Resource.yojson_of_t resources))] in
       let fields = match next_cursor with Some c -> fields @ [("nextCursor", `String c)] | None -> fields in
       send (Codec.encode_result id (`Assoc fields))
     | None -> send (Codec.encode_error id (Error.method_not_found "resources not configured")))
  | Router.Resource_read uri ->
    (match server.resource_read with
     | Some handler ->
       let hooks = server.hooks in
       (match hooks.before_resource_read (ctx ()) uri with
        | Error e -> send (Codec.encode_error id e)
        | Ok () ->
          match handler (ctx ()) uri with
          | Ok contents ->
            send (Codec.encode_result id (`Assoc [("contents", `List (List.map Resource_contents.yojson_of_t contents))]))
          | Error msg -> send (Codec.encode_error id (Error.internal_error msg)))
     | None -> send (Codec.encode_error id (Error.method_not_found "resources/read not configured")))
  | Router.Resource_templates_list cursor ->
    (match server.resource_templates with
     | Some handler ->
       let (templates, next_cursor) = handler (ctx ()) cursor in
       let fields = [("resourceTemplates", `List (List.map Resource_template.yojson_of_t templates))] in
       let fields = match next_cursor with Some c -> fields @ [("nextCursor", `String c)] | None -> fields in
       send (Codec.encode_result id (`Assoc fields))
     | None -> send (Codec.encode_error id (Error.method_not_found "templates not configured")))
  | Router.Resource_subscribe uri ->
    (match server.resource_subscribe with
     | Some handler -> handler (ctx ()) uri; send (Codec.encode_result id (`Assoc []))
     | None -> send (Codec.encode_error id (Error.method_not_found "subscribe not configured")))
  | Router.Resource_unsubscribe uri ->
    (match server.resource_unsubscribe with
     | Some handler -> handler (ctx ()) uri; send (Codec.encode_result id (`Assoc []))
     | None -> send (Codec.encode_error id (Error.method_not_found "unsubscribe not configured")))
  | Router.Prompt_list cursor ->
    (match server.prompt_list with
     | Some handler ->
       let (prompts, next_cursor) = handler (ctx ()) cursor in
       let fields = [("prompts", `List (List.map Prompt.yojson_of_t prompts))] in
       let fields = match next_cursor with Some c -> fields @ [("nextCursor", `String c)] | None -> fields in
       send (Codec.encode_result id (`Assoc fields))
     | None -> send (Codec.encode_error id (Error.method_not_found "prompts not configured")))
  | Router.Prompt_get (name, args) ->
    (match server.prompt_get with
     | Some handler ->
       (match handler (ctx ()) name args with
        | Ok result -> send (Codec.encode_result id (Prompt_get_result.yojson_of_t result))
        | Error msg -> send (Codec.encode_error id (Error.internal_error msg)))
     | None -> send (Codec.encode_error id (Error.method_not_found "prompts/get not configured")))
  | Router.Completion (ref_val, arg) ->
    (match server.completion with
     | Some handler ->
       let result = handler (ctx ()) ref_val arg in
       send (Codec.encode_result id (Completion_result.yojson_of_t result))
     | None -> send (Codec.encode_error id (Error.method_not_found "completion not configured")))
  | Router.Logging_set_level level ->
    (match server.logging_set_level with
     | Some handler -> handler (ctx ()) level; send (Codec.encode_result id (`Assoc []))
     | None -> send (Codec.encode_error id (Error.method_not_found "logging not configured")))

let handle_notification session ~notify notification =
  match notification with
  | Message.Initialized -> ignore (Lifecycle.on_initialized session.Session.lifecycle)
  | Message.Cancelled params ->
    Cancel.cancel session.Session.cancel params.request_id params.reason;
    let reason = match params.reason with Some r -> r | None -> "no reason" in
    notify (Logging.yojson_of_notification
      { Logging.level = Logging_level.Info; logger = Some "mcp";
        data = `String (Printf.sprintf "request %s cancelled: %s"
          (Yojson.Safe.to_string (Id.yojson_of_t params.request_id)) reason) })
  | Message.Roots_list_changed -> ()
  | Message.Progress _json -> ()
  | Message.Unknown_notification _ -> ()

let handle_single ~server ~session ~send ~notify ~is_cancelled (incoming : Message.incoming)
    : Yojson.Safe.t option =
  let response = ref None in
  let capture_send json = response := Some json; send json in
  (match incoming with
   | Message.Request (id, request) ->
     if Hashtbl.mem session.Session.used_ids id then
       capture_send (Codec.encode_error id (Error.invalid_request "duplicate request ID"))
     else begin
       Hashtbl.replace session.Session.used_ids id ();
       match Lifecycle.check_request session.Session.lifecycle request with
       | Error e -> capture_send (Codec.encode_error id e)
       | Ok () ->
         match Router.route server request with
         | Error e -> capture_send (Codec.encode_error id e)
         | Ok route ->
           handle_request session ~server ~send:capture_send ~notify ~is_cancelled id route
     end
   | Message.Notification notification ->
     handle_notification session ~notify notification
   | Message.Response _ -> ()
   | Message.Batch _ -> ());
  !response

let handle_incoming ~server ~session ~send ~notify ~is_cancelled (incoming : Message.incoming) =
  match incoming with
  | Message.Batch items ->
    List.iter (fun item ->
      ignore (handle_single ~server ~session ~send ~notify ~is_cancelled item)
    ) items
  | _ ->
    ignore (handle_single ~server ~session ~send ~notify ~is_cancelled incoming)
