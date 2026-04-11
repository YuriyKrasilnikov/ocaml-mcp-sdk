open Mcp_protocol

let json = Helpers.json

(* ── Happy path: roundtrip ───────────────────────────────────── *)

let test_content_text_roundtrip () =
  let c = Content.text "hello" in
  let j = Content.yojson_of_t c in
  let c' = Content.t_of_yojson j in
  match c' with Content.Text { text; _ } -> Alcotest.(check string) "text" "hello" text | _ -> Alcotest.fail "wrong type"

let test_content_image_roundtrip () =
  let c = Content.image ~data:"abc" ~mime_type:"image/png" in
  let j = Content.yojson_of_t c in
  let c' = Content.t_of_yojson j in
  match c' with Content.Image { data; mime_type; _ } ->
    Alcotest.(check string) "data" "abc" data;
    Alcotest.(check string) "mime" "image/png" mime_type
  | _ -> Alcotest.fail "wrong type"

let test_content_audio_roundtrip () =
  let c = Content.audio ~data:"wav" ~mime_type:"audio/wav" in
  let j = Content.yojson_of_t c in
  let c' = Content.t_of_yojson j in
  match c' with Content.Audio { data; mime_type; _ } ->
    Alcotest.(check string) "data" "wav" data;
    Alcotest.(check string) "mime" "audio/wav" mime_type
  | _ -> Alcotest.fail "wrong type"

let test_content_resource_roundtrip () =
  let r = `Assoc [("uri", `String "file:///x"); ("text", `String "hi")] in
  let c = Content.resource r in
  let j = Content.yojson_of_t c in
  let c' = Content.t_of_yojson j in
  match c' with Content.Resource { resource; _ } ->
    Alcotest.(check bool) "resource" true (resource = r)
  | _ -> Alcotest.fail "wrong type"

let test_tool_roundtrip () =
  let t = { Tool.name = "echo"; description = Some "desc";
            input_schema = `Assoc [("type", `String "object")];
            annotations = None } in
  let j = Tool.yojson_of_t t in
  let t' = Tool.t_of_yojson j in
  Alcotest.(check string) "name" "echo" t'.name;
  Alcotest.(check string) "desc" "desc" (Option.get t'.description)

let test_resource_roundtrip () =
  let r = { Resource.uri = "file:///x"; name = "x"; description = None; mime_type = Some "text/plain"; annotations = None; size = None } in
  let j = Resource.yojson_of_t r in
  let r' = Resource.t_of_yojson j in
  Alcotest.(check string) "uri" "file:///x" r'.uri;
  Alcotest.(check string) "name" "x" r'.name

let test_resource_contents_text () =
  let c = Resource_contents.text ~uri:"file:///x" "hello" in
  let j = Resource_contents.yojson_of_t c in
  let c' = Resource_contents.t_of_yojson j in
  match c' with Resource_contents.Text { text; _ } -> Alcotest.(check string) "text" "hello" text | _ -> Alcotest.fail "wrong"

let test_resource_contents_blob () =
  let c = Resource_contents.blob ~uri:"file:///x" "base64data" in
  let j = Resource_contents.yojson_of_t c in
  let c' = Resource_contents.t_of_yojson j in
  match c' with Resource_contents.Blob { blob; _ } -> Alcotest.(check string) "blob" "base64data" blob | _ -> Alcotest.fail "wrong"

let test_logging_level_all () =
  let levels = [Logging_level.Debug; Info; Notice; Warning; Error; Critical; Alert; Emergency] in
  List.iter (fun l ->
    let s = Logging_level.to_string l in
    let l' = Logging_level.of_string s in
    Alcotest.(check bool) s true (Logging_level.to_int l = Logging_level.to_int l')
  ) levels

let test_resource_annotations () =
  let j = json {|{"uri":"file:///x","name":"x","annotations":{"audience":["user"],"priority":0.8}}|} in
  let r = Resource.t_of_yojson j in
  Alcotest.(check string) "uri" "file:///x" r.uri;
  Alcotest.(check bool) "has annotations" true (Option.is_some r.annotations)

let test_resource_size () =
  let j = json {|{"uri":"file:///x","name":"x","size":1024}|} in
  let r = Resource.t_of_yojson j in
  Alcotest.(check (option int)) "size" (Some 1024) r.size

let test_resource_template_annotations () =
  let j = json {|{"uriTemplate":"file:///{path}","name":"files","annotations":{"priority":0.5}}|} in
  let t = Resource_template.t_of_yojson j in
  Alcotest.(check bool) "has annotations" true (Option.is_some t.annotations)

let test_resource_template_roundtrip () =
  let t = { Resource_template.uri_template = "file:///{path}"; name = "files";
            description = Some "all files"; mime_type = None; annotations = None } in
  let t' = Resource_template.t_of_yojson (Resource_template.yojson_of_t t) in
  Alcotest.(check string) "template" "file:///{path}" t'.uri_template;
  Alcotest.(check string) "name" "files" t'.name

let test_prompt_roundtrip () =
  let p = { Prompt.name = "greet"; description = Some "hi";
            arguments = Some [{ Prompt_argument.name = "who"; description = None; required = Some true }] } in
  let j = Prompt.yojson_of_t p in
  let p' = Prompt.t_of_yojson j in
  Alcotest.(check string) "name" "greet" p'.name

let test_prompt_argument_roundtrip () =
  let a = { Prompt_argument.name = "code"; description = Some "source"; required = Some true } in
  let a' = Prompt_argument.t_of_yojson (Prompt_argument.yojson_of_t a) in
  Alcotest.(check string) "name" "code" a'.name;
  Alcotest.(check (option bool)) "required" (Some true) a'.required

let test_completion_ref_prompt () =
  let j = json {|{"type":"ref/prompt","name":"greet"}|} in
  match Completion_ref.t_of_yojson j with
  | Completion_ref.Prompt_ref { name } -> Alcotest.(check string) "name" "greet" name
  | _ -> Alcotest.fail "wrong ref type"

let test_completion_ref_resource () =
  let j = json {|{"type":"ref/resource","uri":"file:///x"}|} in
  match Completion_ref.t_of_yojson j with
  | Completion_ref.Resource_ref { uri } -> Alcotest.(check string) "uri" "file:///x" uri
  | _ -> Alcotest.fail "wrong ref type"

let test_completion_arg_roundtrip () =
  let j = json {|{"name":"lang","value":"py"}|} in
  let a = Completion_arg.t_of_yojson j in
  Alcotest.(check string) "name" "lang" a.name;
  Alcotest.(check string) "value" "py" a.value

let test_completion_result_encode () =
  let r = { Completion_result.values = ["python"; "pytorch"]; total = Some 10; has_more = Some true } in
  let j = Completion_result.yojson_of_t r in
  match j with
  | `Assoc [("completion", `Assoc fields)] ->
    Alcotest.(check bool) "has values" true (List.mem_assoc "values" fields);
    Alcotest.(check bool) "has total" true (List.mem_assoc "total" fields);
    Alcotest.(check bool) "has hasMore" true (List.mem_assoc "hasMore" fields)
  | _ -> Alcotest.fail "wrong structure"

let test_sampling_params_encode () =
  let msg = { Prompt_message.role = "user"; content = Content.text "hello" } in
  let p = { Sampling_params.messages = [msg]; model_preferences = None;
            system_prompt = Some "be helpful"; max_tokens = 100 } in
  let j = Sampling_params.yojson_of_t p in
  match j with
  | `Assoc fields ->
    Alcotest.(check bool) "has messages" true (List.mem_assoc "messages" fields);
    Alcotest.(check bool) "has maxTokens" true (List.mem_assoc "maxTokens" fields);
    Alcotest.(check bool) "has systemPrompt" true (List.mem_assoc "systemPrompt" fields)
  | _ -> Alcotest.fail "wrong structure"

let test_sampling_result_decode () =
  let j = json {|{"role":"assistant","content":{"type":"text","text":"Paris"},"model":"claude","stopReason":"endTurn"}|} in
  let r = Sampling_result.t_of_yojson j in
  Alcotest.(check string) "role" "assistant" r.role;
  Alcotest.(check string) "model" "claude" r.model;
  Alcotest.(check (option string)) "stop" (Some "endTurn") r.stop_reason

let test_model_hint_roundtrip () =
  let h = { Model_hint.name = "claude-3-sonnet" } in
  let h' = Model_hint.t_of_yojson (Model_hint.yojson_of_t h) in
  Alcotest.(check string) "name" "claude-3-sonnet" h'.name

let test_model_preferences_encode () =
  let p = { Model_preferences.hints = Some [{ Model_hint.name = "claude" }];
            cost_priority = Some 0.3; speed_priority = Some 0.8;
            intelligence_priority = Some 0.5 } in
  let j = Model_preferences.yojson_of_t p in
  match j with
  | `Assoc fields ->
    Alcotest.(check bool) "has hints" true (List.mem_assoc "hints" fields);
    Alcotest.(check bool) "has costPriority" true (List.mem_assoc "costPriority" fields)
  | _ -> Alcotest.fail "wrong structure"

let test_root_decode () =
  let j = json {|{"uri":"file:///home/user","name":"project"}|} in
  let r = Root.t_of_yojson j in
  Alcotest.(check string) "uri" "file:///home/user" r.uri;
  Alcotest.(check (option string)) "name" (Some "project") r.name

let test_server_info_roundtrip () =
  let s = { Server_info.name = "test"; version = "1.0" } in
  let s' = Server_info.t_of_yojson (Server_info.yojson_of_t s) in
  Alcotest.(check string) "name" "test" s'.name;
  Alcotest.(check string) "version" "1.0" s'.version

let test_capabilities_roundtrip () =
  let c = { Capabilities.tools = Some { Capabilities.Tools.list_changed = Some true };
            resources = Some { Capabilities.Resources.list_changed = Some true; subscribe = Some true };
            prompts = Some { Capabilities.Prompts.list_changed = Some false };
            logging = Some (`Assoc []); completions = Some (`Assoc []) } in
  let j = Capabilities.yojson_of_t c in
  let c' = Capabilities.t_of_yojson j in
  Alcotest.(check bool) "has tools" true (Option.is_some c'.tools);
  Alcotest.(check bool) "has resources" true (Option.is_some c'.resources);
  Alcotest.(check bool) "has prompts" true (Option.is_some c'.prompts)

let test_progress_notification_encode () =
  let p = { Progress.token = Id.Int 1; progress = 0.5; total = Some 1.0; message = Some "halfway" } in
  let j = Progress.yojson_of_notification p in
  match j with
  | `Assoc fields ->
    Alcotest.(check string) "method" "notifications/progress"
      (match List.assoc "method" fields with `String s -> s | _ -> "");
    (match List.assoc "params" fields with
     | `Assoc params ->
       Alcotest.(check bool) "has progressToken" true (List.mem_assoc "progressToken" params);
       Alcotest.(check bool) "has progress" true (List.mem_assoc "progress" params)
     | _ -> Alcotest.fail "params not object")
  | _ -> Alcotest.fail "not object"

let test_logging_notification_encode () =
  let l = { Logging.level = Logging_level.Error; logger = Some "db"; data = `String "fail" } in
  let j = Logging.yojson_of_notification l in
  match j with
  | `Assoc fields ->
    Alcotest.(check string) "method" "notifications/message"
      (match List.assoc "method" fields with `String s -> s | _ -> "");
    (match List.assoc "params" fields with
     | `Assoc params ->
       Alcotest.(check bool) "has level" true (List.mem_assoc "level" params);
       Alcotest.(check bool) "has data" true (List.mem_assoc "data" params);
       Alcotest.(check bool) "has logger" true (List.mem_assoc "logger" params)
     | _ -> Alcotest.fail "params not object")
  | _ -> Alcotest.fail "not object"

let test_call_tool_result_roundtrip () =
  let r = { Call_tool_result.content = [Content.text "hello"; Content.image ~data:"abc" ~mime_type:"image/png"];
            is_error = false; meta = None } in
  let j = Call_tool_result.yojson_of_t r in
  let r2 = Call_tool_result.t_of_yojson j in
  Alcotest.(check int) "content count" 2 (List.length r2.content);
  Alcotest.(check bool) "is_error" false r2.is_error;
  Alcotest.(check bool) "meta none" true (Option.is_none r2.meta)

let test_call_tool_result_with_error () =
  let r = { Call_tool_result.content = [Content.text "oops"];
            is_error = true; meta = Some (`Assoc [("retry", `Bool true)]) } in
  let j = Call_tool_result.yojson_of_t r in
  let r2 = Call_tool_result.t_of_yojson j in
  Alcotest.(check bool) "is_error" true r2.is_error;
  Alcotest.(check bool) "meta some" true (Option.is_some r2.meta)

let test_prompt_message_roundtrip () =
  let m = { Prompt_message.role = "user"; content = Content.text "hello" } in
  let j = Prompt_message.yojson_of_t m in
  let m2 = Prompt_message.t_of_yojson j in
  Alcotest.(check string) "role" "user" m2.role;
  match m2.content with
  | Content.Text { text; _ } -> Alcotest.(check string) "text" "hello" text
  | _ -> Alcotest.fail "expected text content"

let test_prompt_message_assistant () =
  let m = { Prompt_message.role = "assistant"; content = Content.image ~data:"img" ~mime_type:"image/png" } in
  let j = Prompt_message.yojson_of_t m in
  let m2 = Prompt_message.t_of_yojson j in
  Alcotest.(check string) "role" "assistant" m2.role;
  match m2.content with
  | Content.Image { data; mime_type; _ } ->
    Alcotest.(check string) "data" "img" data;
    Alcotest.(check string) "mime" "image/png" mime_type
  | _ -> Alcotest.fail "expected image content"

let test_prompt_get_result_roundtrip () =
  let r = { Prompt_get_result.description = Some "greet";
            messages = [{ Prompt_message.role = "user"; content = Content.text "hi" }];
            meta = None } in
  let j = Prompt_get_result.yojson_of_t r in
  let r2 = Prompt_get_result.t_of_yojson j in
  Alcotest.(check (option string)) "desc" (Some "greet") r2.description;
  Alcotest.(check int) "msgs" 1 (List.length r2.messages)

let test_tool_annotations_roundtrip () =
  let a = { Tool_annotations.title = Some "My Tool";
            read_only_hint = Some true; destructive_hint = Some false;
            idempotent_hint = None; open_world_hint = Some true } in
  let j = Tool_annotations.yojson_of_t a in
  let a2 = Tool_annotations.t_of_yojson j in
  Alcotest.(check (option string)) "title" (Some "My Tool") a2.title;
  Alcotest.(check (option bool)) "readOnly" (Some true) a2.read_only_hint;
  Alcotest.(check (option bool)) "destructive" (Some false) a2.destructive_hint;
  Alcotest.(check (option bool)) "idempotent" None a2.idempotent_hint;
  Alcotest.(check (option bool)) "openWorld" (Some true) a2.open_world_hint

let test_annotations_roundtrip () =
  let a = { Annotations.audience = Some ["user"; "assistant"]; priority = Some 0.8 } in
  let j = Annotations.yojson_of_t a in
  let a2 = Annotations.t_of_yojson j in
  Alcotest.(check (option (list string))) "audience" (Some ["user"; "assistant"]) a2.audience;
  match a2.priority with
  | Some p -> Alcotest.(check bool) "priority ~0.8" true (Float.abs (p -. 0.8) < 0.001)
  | None -> Alcotest.fail "expected priority"

let test_model_preferences_roundtrip () =
  let p = { Model_preferences.hints = Some [{ Model_hint.name = "claude" }];
            cost_priority = Some 0.3; speed_priority = Some 0.8;
            intelligence_priority = Some 0.5 } in
  let j = Model_preferences.yojson_of_t p in
  let p2 = Model_preferences.t_of_yojson j in
  (match p2.hints with
   | Some [h] -> Alcotest.(check string) "hint" "claude" h.name
   | _ -> Alcotest.fail "expected one hint");
  (match p2.cost_priority with
   | Some c -> Alcotest.(check bool) "cost" true (Float.abs (c -. 0.3) < 0.001)
   | None -> Alcotest.fail "expected cost");
  (match p2.speed_priority with
   | Some s -> Alcotest.(check bool) "speed" true (Float.abs (s -. 0.8) < 0.001)
   | None -> Alcotest.fail "expected speed")

let test_sampling_params_roundtrip () =
  let msg = { Prompt_message.role = "user"; content = Content.text "hello" } in
  let p = { Sampling_params.messages = [msg]; model_preferences = None;
            system_prompt = Some "be helpful"; max_tokens = 100 } in
  let j = Sampling_params.yojson_of_t p in
  let p2 = Sampling_params.t_of_yojson j in
  Alcotest.(check int) "msgs" 1 (List.length p2.messages);
  Alcotest.(check int) "max_tokens" 100 p2.max_tokens;
  Alcotest.(check (option string)) "system" (Some "be helpful") p2.system_prompt;
  Alcotest.(check bool) "prefs none" true (Option.is_none p2.model_preferences)

let test_sampling_params_with_prefs () =
  let msg = { Prompt_message.role = "user"; content = Content.text "hello" } in
  let prefs = { Model_preferences.hints = Some [{ Model_hint.name = "claude" }];
                cost_priority = None; speed_priority = None; intelligence_priority = None } in
  let p = { Sampling_params.messages = [msg]; model_preferences = Some prefs;
            system_prompt = None; max_tokens = 50 } in
  let j = Sampling_params.yojson_of_t p in
  let p2 = Sampling_params.t_of_yojson j in
  (match p2.model_preferences with
   | Some mp ->
     (match mp.hints with
      | Some [h] -> Alcotest.(check string) "hint" "claude" h.name
      | _ -> Alcotest.fail "expected hint")
   | None -> Alcotest.fail "expected prefs")

(* ── Negative ────────────────────────────────────────────────── *)

let test_content_unknown_type () =
  let j = json {|{"type":"video","data":"x"}|} in
  match Content.t_of_yojson j with exception _ -> () | _ -> Alcotest.fail "reject unknown content type"

let test_content_missing_text () =
  let j = json {|{"type":"text"}|} in
  match Content.t_of_yojson j with exception _ -> () | _ -> Alcotest.fail "reject missing text"

let test_content_missing_data () =
  let j = json {|{"type":"image","mimeType":"image/png"}|} in
  match Content.t_of_yojson j with exception _ -> () | _ -> Alcotest.fail "reject missing data"

let test_tool_missing_name () =
  let j = json {|{"inputSchema":{"type":"object"}}|} in
  match Tool.t_of_yojson j with exception _ -> () | _ -> Alcotest.fail "reject missing name"

let test_resource_missing_uri () =
  let j = json {|{"name":"x"}|} in
  match Resource.t_of_yojson j with exception _ -> () | _ -> Alcotest.fail "reject missing uri"

let test_resource_missing_name () =
  let j = json {|{"uri":"file:///x"}|} in
  match Resource.t_of_yojson j with exception _ -> () | _ -> Alcotest.fail "reject missing name"

let test_resource_contents_neither () =
  let j = json {|{"uri":"file:///x"}|} in
  match Resource_contents.t_of_yojson j with exception _ -> () | _ -> Alcotest.fail "reject neither text nor blob"

let test_logging_level_unknown () =
  match Logging_level.of_string "verbose" with exception _ -> () | _ -> Alcotest.fail "reject unknown level"

let test_prompt_missing_name () =
  let j = json {|{"description":"hi"}|} in
  match Prompt.t_of_yojson j with exception _ -> () | _ -> Alcotest.fail "reject missing name"

let test_resource_template_missing_template () =
  let j = json {|{"name":"files"}|} in
  match Resource_template.t_of_yojson j with exception _ -> () | _ -> Alcotest.fail "reject missing uriTemplate"

let test_completion_ref_unknown_type () =
  let j = json {|{"type":"ref/unknown","name":"x"}|} in
  match Completion_ref.t_of_yojson j with exception _ -> () | _ -> Alcotest.fail "reject unknown ref type"

let test_completion_arg_missing_name () =
  let j = json {|{"value":"x"}|} in
  match Completion_arg.t_of_yojson j with exception _ -> () | _ -> Alcotest.fail "reject missing name"

let test_sampling_result_missing_model () =
  let j = json {|{"role":"assistant","content":{"type":"text","text":"x"}}|} in
  match Sampling_result.t_of_yojson j with exception _ -> () | _ -> Alcotest.fail "reject missing model"

let test_root_missing_uri () =
  let j = json {|{"name":"x"}|} in
  match Root.t_of_yojson j with exception _ -> () | _ -> Alcotest.fail "reject missing uri"

(* ── Boundary ────────────────────────────────────────────────── *)

let test_content_empty_text () =
  let c = Content.text "" in
  match Content.t_of_yojson (Content.yojson_of_t c) with
  | Content.Text { text; _ } -> Alcotest.(check string) "empty" "" text
  | _ -> Alcotest.fail "wrong type"

let test_content_empty_data () =
  let c = Content.image ~data:"" ~mime_type:"image/png" in
  match Content.t_of_yojson (Content.yojson_of_t c) with
  | Content.Image { data; _ } -> Alcotest.(check string) "empty" "" data
  | _ -> Alcotest.fail "wrong type"

let test_tool_with_annotations () =
  let a = { Tool_annotations.title = Some "Echo";
            read_only_hint = Some true; destructive_hint = None;
            idempotent_hint = None; open_world_hint = None } in
  let t = { Tool.name = "echo"; description = None;
            input_schema = `Assoc [("type", `String "object")];
            annotations = Some a } in
  let t' = Tool.t_of_yojson (Tool.yojson_of_t t) in
  Alcotest.(check bool) "has annotations" true (Option.is_some t'.annotations)

let test_resource_all_none () =
  let r = { Resource.uri = "x"; name = "x"; description = None;
            mime_type = None; annotations = None; size = None } in
  let r' = Resource.t_of_yojson (Resource.yojson_of_t r) in
  Alcotest.(check (option string)) "no desc" None r'.description;
  Alcotest.(check (option int)) "no size" None r'.size

let test_prompt_no_args () =
  let p = { Prompt.name = "x"; description = None; arguments = None } in
  let p' = Prompt.t_of_yojson (Prompt.yojson_of_t p) in
  Alcotest.(check bool) "no args" true (Option.is_none p'.arguments)

let test_prompt_empty_args () =
  let p = { Prompt.name = "x"; description = None; arguments = Some [] } in
  let p' = Prompt.t_of_yojson (Prompt.yojson_of_t p) in
  Alcotest.(check bool) "empty args" true (p'.arguments = Some [])

let test_root_no_name () =
  let j = json {|{"uri":"file:///x"}|} in
  let r = Root.t_of_yojson j in
  Alcotest.(check (option string)) "no name" None r.name

let test_capabilities_empty () =
  let c = { Capabilities.tools = None; resources = None; prompts = None;
            logging = None; completions = None } in
  let j = Capabilities.yojson_of_t c in
  let c' = Capabilities.t_of_yojson j in
  Alcotest.(check bool) "no tools" true (Option.is_none c'.tools)

let test_prompt_get_result_no_desc () =
  let r = { Prompt_get_result.description = None; messages = []; meta = Some (`String "x") } in
  let j = Prompt_get_result.yojson_of_t r in
  let r2 = Prompt_get_result.t_of_yojson j in
  Alcotest.(check (option string)) "desc" None r2.description;
  Alcotest.(check int) "msgs" 0 (List.length r2.messages);
  Alcotest.(check bool) "meta" true (Option.is_some r2.meta)

let test_annotations_empty () =
  let a = { Annotations.audience = None; priority = None } in
  let j = Annotations.yojson_of_t a in
  let a2 = Annotations.t_of_yojson j in
  Alcotest.(check (option (list string))) "audience" None a2.audience;
  Alcotest.(check bool) "priority none" true (Option.is_none a2.priority)

let test_model_preferences_empty () =
  let p = { Model_preferences.hints = None; cost_priority = None;
            speed_priority = None; intelligence_priority = None } in
  let j = Model_preferences.yojson_of_t p in
  let p2 = Model_preferences.t_of_yojson j in
  Alcotest.(check bool) "hints none" true (Option.is_none p2.hints);
  Alcotest.(check bool) "cost none" true (Option.is_none p2.cost_priority)

let test_completion_result_roundtrip () =
  let c = { Completion_result.values = ["python"; "perl"]; total = Some 2; has_more = Some false } in
  let j = Completion_result.yojson_of_t c in
  match j with
  | `Assoc [("completion", `Assoc fields)] ->
    (match List.assoc "values" fields with
     | `List [`String "python"; `String "perl"] -> ()
     | _ -> Alcotest.fail "wrong values");
    (match List.assoc_opt "total" fields with
     | Some (`Int 2) -> ()
     | _ -> Alcotest.fail "wrong total")
  | _ -> Alcotest.fail "wrong structure"

let test_completion_result_minimal () =
  let c = { Completion_result.values = []; total = None; has_more = None } in
  let j = Completion_result.yojson_of_t c in
  match j with
  | `Assoc [("completion", `Assoc fields)] ->
    (match List.assoc "values" fields with `List [] -> () | _ -> Alcotest.fail "wrong values");
    Alcotest.(check bool) "no total" false (List.mem_assoc "total" fields)
  | _ -> Alcotest.fail "wrong structure"

(* ── Invariants ──────────────────────────────────────────────── *)

let test_content_type_field () =
  let cases = [Content.text "x"; Content.image ~data:"x" ~mime_type:"image/png";
               Content.audio ~data:"x" ~mime_type:"audio/wav"; Content.resource (`Assoc [])] in
  List.iter (fun c ->
    match Content.yojson_of_t c with
    | `Assoc fields -> Alcotest.(check bool) "has type" true (List.mem_assoc "type" fields)
    | _ -> Alcotest.fail "not object"
  ) cases

let test_logging_level_ordering () =
  let levels = [Logging_level.Emergency; Alert; Critical; Error; Warning; Notice; Info; Debug] in
  let ints = List.map Logging_level.to_int levels in
  let rec is_ascending = function
    | [] | [_] -> true
    | a :: b :: rest -> a < b && is_ascending (b :: rest)
  in
  Alcotest.(check bool) "ascending severity ints" true (is_ascending ints)

(* ── Idempotency ─────────────────────────────────────────────── *)

let test_content_with_vs_without_annotations () =
  let without = Content.text "hello" in
  let with_ann = Content.Text { text = "hello";
    annotations = Some { Annotations.audience = Some ["user"]; priority = Some 0.5 } } in
  let j_without = Content.yojson_of_t without in
  let j_with = Content.yojson_of_t with_ann in
  (* Both decode to text content, but with different annotation presence *)
  (match Content.t_of_yojson j_without with
   | Content.Text { text; annotations } ->
     Alcotest.(check string) "text" "hello" text;
     Alcotest.(check bool) "no annotations" true (Option.is_none annotations)
   | _ -> Alcotest.fail "expected text");
  (match Content.t_of_yojson j_with with
   | Content.Text { text; annotations } ->
     Alcotest.(check string) "text" "hello" text;
     Alcotest.(check bool) "has annotations" true (Option.is_some annotations)
   | _ -> Alcotest.fail "expected text")

let test_resource_contents_text_vs_blob () =
  let text = Resource_contents.text ~uri:"file:///x" "hello" in
  let blob = Resource_contents.blob ~uri:"file:///x" "base64" in
  let jt = Resource_contents.yojson_of_t text in
  let jb = Resource_contents.yojson_of_t blob in
  (match Resource_contents.t_of_yojson jt with
   | Resource_contents.Text { text = t; _ } -> Alcotest.(check string) "text" "hello" t
   | _ -> Alcotest.fail "expected text");
  (match Resource_contents.t_of_yojson jb with
   | Resource_contents.Blob { blob = b; _ } -> Alcotest.(check string) "blob" "base64" b
   | _ -> Alcotest.fail "expected blob")

let test_content_encode_idempotent () =
  let c = Content.text "hello" in
  let j1 = Content.yojson_of_t c |> Yojson.Safe.to_string in
  let j2 = Content.yojson_of_t c |> Yojson.Safe.to_string in
  Alcotest.(check string) "same" j1 j2

let test_error_roundtrip_idempotent () =
  let e = Error.make ~code:(-32601) ~message:"not found" () in
  let j1 = Error.yojson_of_t e |> Yojson.Safe.to_string in
  let e' = Error.t_of_yojson (Error.yojson_of_t e) in
  let j2 = Error.yojson_of_t e' |> Yojson.Safe.to_string in
  Alcotest.(check string) "same after roundtrip" j1 j2

let test_tool_roundtrip_idempotent () =
  let t = { Tool.name = "echo"; description = Some "desc";
            input_schema = `Assoc [("type", `String "object")];
            annotations = None } in
  let j1 = Tool.yojson_of_t t |> Yojson.Safe.to_string in
  let t' = Tool.t_of_yojson (Tool.yojson_of_t t) in
  let j2 = Tool.yojson_of_t t' |> Yojson.Safe.to_string in
  Alcotest.(check string) "same after roundtrip" j1 j2

let test_resource_roundtrip_idempotent () =
  let r = { Resource.uri = "file:///x"; name = "x"; description = Some "d";
            mime_type = Some "text/plain"; annotations = None; size = Some 42 } in
  let j1 = Resource.yojson_of_t r |> Yojson.Safe.to_string in
  let r' = Resource.t_of_yojson (Resource.yojson_of_t r) in
  let j2 = Resource.yojson_of_t r' |> Yojson.Safe.to_string in
  Alcotest.(check string) "same after roundtrip" j1 j2

let tests = [
  ("types happy", [
    Alcotest.test_case "content text" `Quick test_content_text_roundtrip;
    Alcotest.test_case "content image" `Quick test_content_image_roundtrip;
    Alcotest.test_case "content audio" `Quick test_content_audio_roundtrip;
    Alcotest.test_case "content resource" `Quick test_content_resource_roundtrip;
    Alcotest.test_case "tool" `Quick test_tool_roundtrip;
    Alcotest.test_case "resource" `Quick test_resource_roundtrip;
    Alcotest.test_case "resource contents text" `Quick test_resource_contents_text;
    Alcotest.test_case "resource contents blob" `Quick test_resource_contents_blob;
    Alcotest.test_case "logging levels" `Quick test_logging_level_all;
    Alcotest.test_case "resource annotations" `Quick test_resource_annotations;
    Alcotest.test_case "resource size" `Quick test_resource_size;
    Alcotest.test_case "resource template annotations" `Quick test_resource_template_annotations;
    Alcotest.test_case "resource template" `Quick test_resource_template_roundtrip;
    Alcotest.test_case "prompt" `Quick test_prompt_roundtrip;
    Alcotest.test_case "prompt argument" `Quick test_prompt_argument_roundtrip;
    Alcotest.test_case "completion ref prompt" `Quick test_completion_ref_prompt;
    Alcotest.test_case "completion ref resource" `Quick test_completion_ref_resource;
    Alcotest.test_case "completion arg" `Quick test_completion_arg_roundtrip;
    Alcotest.test_case "completion result" `Quick test_completion_result_encode;
    Alcotest.test_case "sampling params" `Quick test_sampling_params_encode;
    Alcotest.test_case "sampling result" `Quick test_sampling_result_decode;
    Alcotest.test_case "model hint" `Quick test_model_hint_roundtrip;
    Alcotest.test_case "model preferences" `Quick test_model_preferences_encode;
    Alcotest.test_case "root" `Quick test_root_decode;
    Alcotest.test_case "server info" `Quick test_server_info_roundtrip;
    Alcotest.test_case "capabilities" `Quick test_capabilities_roundtrip;
    Alcotest.test_case "progress notification" `Quick test_progress_notification_encode;
    Alcotest.test_case "logging notification" `Quick test_logging_notification_encode;
    Alcotest.test_case "call tool result" `Quick test_call_tool_result_roundtrip;
    Alcotest.test_case "call tool result error" `Quick test_call_tool_result_with_error;
    Alcotest.test_case "prompt message user" `Quick test_prompt_message_roundtrip;
    Alcotest.test_case "prompt message assistant" `Quick test_prompt_message_assistant;
    Alcotest.test_case "prompt get result" `Quick test_prompt_get_result_roundtrip;
    Alcotest.test_case "tool annotations" `Quick test_tool_annotations_roundtrip;
    Alcotest.test_case "annotations" `Quick test_annotations_roundtrip;
    Alcotest.test_case "model preferences roundtrip" `Quick test_model_preferences_roundtrip;
    Alcotest.test_case "sampling params roundtrip" `Quick test_sampling_params_roundtrip;
    Alcotest.test_case "sampling params with prefs" `Quick test_sampling_params_with_prefs;
  ]);
  ("types negative", [
    Alcotest.test_case "content unknown type" `Quick test_content_unknown_type;
    Alcotest.test_case "content missing text" `Quick test_content_missing_text;
    Alcotest.test_case "content missing data" `Quick test_content_missing_data;
    Alcotest.test_case "tool missing name" `Quick test_tool_missing_name;
    Alcotest.test_case "resource missing uri" `Quick test_resource_missing_uri;
    Alcotest.test_case "resource missing name" `Quick test_resource_missing_name;
    Alcotest.test_case "resource contents neither" `Quick test_resource_contents_neither;
    Alcotest.test_case "logging level unknown" `Quick test_logging_level_unknown;
    Alcotest.test_case "prompt missing name" `Quick test_prompt_missing_name;
    Alcotest.test_case "resource template missing" `Quick test_resource_template_missing_template;
    Alcotest.test_case "completion ref unknown" `Quick test_completion_ref_unknown_type;
    Alcotest.test_case "completion arg missing name" `Quick test_completion_arg_missing_name;
    Alcotest.test_case "sampling result missing model" `Quick test_sampling_result_missing_model;
    Alcotest.test_case "root missing uri" `Quick test_root_missing_uri;
  ]);
  ("types boundary", [
    Alcotest.test_case "content empty text" `Quick test_content_empty_text;
    Alcotest.test_case "content empty data" `Quick test_content_empty_data;
    Alcotest.test_case "tool with annotations" `Quick test_tool_with_annotations;
    Alcotest.test_case "resource all none" `Quick test_resource_all_none;
    Alcotest.test_case "prompt no args" `Quick test_prompt_no_args;
    Alcotest.test_case "prompt empty args" `Quick test_prompt_empty_args;
    Alcotest.test_case "root no name" `Quick test_root_no_name;
    Alcotest.test_case "capabilities empty" `Quick test_capabilities_empty;
    Alcotest.test_case "prompt get result no desc" `Quick test_prompt_get_result_no_desc;
    Alcotest.test_case "annotations empty" `Quick test_annotations_empty;
    Alcotest.test_case "model preferences empty" `Quick test_model_preferences_empty;
    Alcotest.test_case "completion result roundtrip" `Quick test_completion_result_roundtrip;
    Alcotest.test_case "completion result minimal" `Quick test_completion_result_minimal;
  ]);
  ("types equivalence", [
    Alcotest.test_case "content text with vs without annotations" `Quick test_content_with_vs_without_annotations;
    Alcotest.test_case "resource contents text vs blob" `Quick test_resource_contents_text_vs_blob;
  ]);
  ("types invariants", [
    Alcotest.test_case "content type field" `Quick test_content_type_field;
    Alcotest.test_case "logging level ordering" `Quick test_logging_level_ordering;
  ]);
  ("types idempotency", [
    Alcotest.test_case "content encode idempotent" `Quick test_content_encode_idempotent;
    Alcotest.test_case "error roundtrip idempotent" `Quick test_error_roundtrip_idempotent;
    Alcotest.test_case "tool roundtrip idempotent" `Quick test_tool_roundtrip_idempotent;
    Alcotest.test_case "resource roundtrip idempotent" `Quick test_resource_roundtrip_idempotent;
  ]);
]
