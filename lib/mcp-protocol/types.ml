(** MCP protocol types for specification version 2025-03-26.

    All types support JSON roundtrip via [yojson_of_t] / [t_of_yojson].
    Types are grouped by their role in the protocol: content, tools,
    resources, prompts, progress, logging, completion, sampling, roots,
    and server metadata. *)

open Ppx_yojson_conv_lib.Yojson_conv.Primitives

type json = Yojson.Safe.t

let yojson_of_json (x : json) : Yojson.Safe.t = x
let json_of_yojson (x : Yojson.Safe.t) : json = x

(* ── Annotations ─────────────────────────────────────────────── *)

(** Hints for the client about how to use or display content.

    [audience] indicates intended recipients (e.g. ["user"], ["assistant"]).
    [priority] ranges from 0.0 (least important) to 1.0 (most important). *)
module Annotations = struct
  type t = {
    audience : string list option; [@yojson.option]
    priority : float option; [@yojson.option]
  } [@@deriving yojson]
end

(* ── Content ─────────────────────────────────────────────────── *)

(** Content blocks in tool results, prompt messages, and sampling.

    Each variant carries optional annotations for client display hints. *)
module Content = struct
  type t =
    | Text of { text : string; annotations : Annotations.t option }
    | Image of { data : string; mime_type : string; annotations : Annotations.t option }
    | Audio of { data : string; mime_type : string; annotations : Annotations.t option }
    | Resource of { resource : json; annotations : Annotations.t option }

  let text s = Text { text = s; annotations = None }
  let image ~data ~mime_type = Image { data; mime_type; annotations = None }
  let audio ~data ~mime_type = Audio { data; mime_type; annotations = None }
  let resource r = Resource { resource = r; annotations = None }

  let annotations_fields = function
    | None -> []
    | Some a -> [("annotations", Annotations.yojson_of_t a)]

  let parse_annotations fields =
    match List.assoc_opt "annotations" fields with
    | Some j -> Some (Annotations.t_of_yojson j)
    | None -> None

  let yojson_of_t = function
    | Text { text; annotations } ->
      `Assoc ([("type", `String "text"); ("text", `String text)] @ annotations_fields annotations)
    | Image { data; mime_type; annotations } ->
      `Assoc ([("type", `String "image"); ("data", `String data); ("mimeType", `String mime_type)] @ annotations_fields annotations)
    | Audio { data; mime_type; annotations } ->
      `Assoc ([("type", `String "audio"); ("data", `String data); ("mimeType", `String mime_type)] @ annotations_fields annotations)
    | Resource { resource; annotations } ->
      `Assoc ([("type", `String "resource"); ("resource", resource)] @ annotations_fields annotations)

  let t_of_yojson = function
    | `Assoc fields ->
      let annotations = parse_annotations fields in
      (match List.assoc_opt "type" fields with
       | Some (`String "text") ->
         let text = match List.assoc "text" fields with `String s -> s | _ -> failwith "bad text" in
         Text { text; annotations }
       | Some (`String "image") ->
         let data = match List.assoc "data" fields with `String s -> s | _ -> failwith "bad data" in
         let mime_type = match List.assoc "mimeType" fields with `String s -> s | _ -> failwith "bad mimeType" in
         Image { data; mime_type; annotations }
       | Some (`String "audio") ->
         let data = match List.assoc "data" fields with `String s -> s | _ -> failwith "bad data" in
         let mime_type = match List.assoc "mimeType" fields with `String s -> s | _ -> failwith "bad mimeType" in
         Audio { data; mime_type; annotations }
       | Some (`String "resource") ->
         let resource = List.assoc "resource" fields in
         Resource { resource; annotations }
       | _ -> failwith "unknown content type")
    | _ -> failwith "content must be object"
end

(* ── Tools ───────────────────────────────────────────────────── *)

(** Behavioral hints about a tool. All fields are advisory. *)
module Tool_annotations = struct
  type t = {
    title : string option; [@yojson.option]
    read_only_hint : bool option; [@yojson.option] [@key "readOnlyHint"]
    destructive_hint : bool option; [@yojson.option] [@key "destructiveHint"]
    idempotent_hint : bool option; [@yojson.option] [@key "idempotentHint"]
    open_world_hint : bool option; [@yojson.option] [@key "openWorldHint"]
  } [@@deriving yojson]
end

(** A tool that can be invoked by an MCP client.

    Each tool has a name, optional description, a JSON Schema for
    input parameters, and optional behavioral annotations. *)
module Tool = struct
  type t = {
    name : string;
    description : string option;
    input_schema : json;
    annotations : Tool_annotations.t option;
  }

  let yojson_of_t t =
    let fields = [("name", `String t.name); ("inputSchema", yojson_of_json t.input_schema)] in
    let fields = match t.description with Some d -> ("description", `String d) :: fields | None -> fields in
    let fields = match t.annotations with Some a -> ("annotations", Tool_annotations.yojson_of_t a) :: fields | None -> fields in
    `Assoc fields

  let t_of_yojson = function
    | `Assoc fields ->
      let name = match List.assoc "name" fields with `String s -> s | _ -> failwith "bad name" in
      let description = match List.assoc_opt "description" fields with Some (`String s) -> Some s | _ -> None in
      let input_schema = List.assoc "inputSchema" fields in
      let annotations = match List.assoc_opt "annotations" fields with Some j -> Some (Tool_annotations.t_of_yojson j) | None -> None in
      { name; description; input_schema; annotations }
    | _ -> failwith "tool must be object"
end

(** Result of a [tools/call] request.

    Tool errors use [is_error = true] with an error message in [content],
    not JSON-RPC errors. This lets the LLM see and react to the error. *)
module Call_tool_result = struct
  type t = {
    content : Content.t list;
    is_error : bool;
    meta : json option;
  }

  let yojson_of_t t =
    let content = `List (List.map Content.yojson_of_t t.content) in
    let fields = [("content", content)] in
    let fields = if t.is_error then ("isError", `Bool true) :: fields else fields in
    let fields = match t.meta with Some m -> ("_meta", m) :: fields | None -> fields in
    `Assoc fields

  let t_of_yojson = function
    | `Assoc fields ->
      let content = match List.assoc "content" fields with
        | `List items -> List.map Content.t_of_yojson items
        | _ -> failwith "content must be array"
      in
      let is_error = match List.assoc_opt "isError" fields with
        | Some (`Bool b) -> b | None -> false | _ -> failwith "isError must be bool"
      in
      let meta = List.assoc_opt "_meta" fields in
      { content; is_error; meta }
    | _ -> failwith "result must be object"
end

(* ── Resources ───────────────────────────────────────────────── *)

(** A resource exposed by an MCP server, identified by URI. *)
module Resource = struct
  type t = {
    uri : string;
    name : string;
    description : string option;
    mime_type : string option;
    annotations : Annotations.t option;
    size : int option;
  }

  let yojson_of_t t =
    let fields = [("uri", `String t.uri); ("name", `String t.name)] in
    let fields = match t.description with Some d -> ("description", `String d) :: fields | None -> fields in
    let fields = match t.mime_type with Some m -> ("mimeType", `String m) :: fields | None -> fields in
    let fields = match t.annotations with Some a -> ("annotations", Annotations.yojson_of_t a) :: fields | None -> fields in
    let fields = match t.size with Some s -> ("size", `Int s) :: fields | None -> fields in
    `Assoc fields

  let t_of_yojson = function
    | `Assoc fields ->
      let uri = match List.assoc "uri" fields with `String s -> s | _ -> failwith "bad uri" in
      let name = match List.assoc "name" fields with `String s -> s | _ -> failwith "bad name" in
      let description = match List.assoc_opt "description" fields with Some (`String s) -> Some s | _ -> None in
      let mime_type = match List.assoc_opt "mimeType" fields with Some (`String s) -> Some s | _ -> None in
      let annotations = match List.assoc_opt "annotations" fields with Some j -> Some (Annotations.t_of_yojson j) | None -> None in
      let size = match List.assoc_opt "size" fields with Some (`Int i) -> Some i | _ -> None in
      { uri; name; description; mime_type; annotations; size }
    | _ -> failwith "resource must be object"
end

(** Content of a resource: text or base64-encoded blob. *)
module Resource_contents = struct
  type t =
    | Text of { uri : string; mime_type : string option; text : string }
    | Blob of { uri : string; mime_type : string option; blob : string }

  let text ~uri ?mime_type s = Text { uri; mime_type; text = s }
  let blob ~uri ?mime_type s = Blob { uri; mime_type; blob = s }

  let yojson_of_t = function
    | Text { uri; mime_type; text } ->
      let fields = [("uri", `String uri); ("text", `String text)] in
      let fields = match mime_type with Some m -> ("mimeType", `String m) :: fields | None -> fields in
      `Assoc fields
    | Blob { uri; mime_type; blob } ->
      let fields = [("uri", `String uri); ("blob", `String blob)] in
      let fields = match mime_type with Some m -> ("mimeType", `String m) :: fields | None -> fields in
      `Assoc fields

  let t_of_yojson = function
    | `Assoc fields ->
      let uri = match List.assoc "uri" fields with `String s -> s | _ -> failwith "bad uri" in
      let mime_type = match List.assoc_opt "mimeType" fields with Some (`String s) -> Some s | _ -> None in
      if List.mem_assoc "text" fields then
        let text = match List.assoc "text" fields with `String s -> s | _ -> failwith "bad text" in
        Text { uri; mime_type; text }
      else if List.mem_assoc "blob" fields then
        let blob = match List.assoc "blob" fields with `String s -> s | _ -> failwith "bad blob" in
        Blob { uri; mime_type; blob }
      else failwith "resource contents must have text or blob"
    | _ -> failwith "resource contents must be object"
end

(** A parameterized resource using URI templates (RFC 6570). *)
module Resource_template = struct
  type t = {
    uri_template : string;
    name : string;
    description : string option;
    mime_type : string option;
    annotations : Annotations.t option;
  }

  let yojson_of_t t =
    let fields = [("uriTemplate", `String t.uri_template); ("name", `String t.name)] in
    let fields = match t.description with Some d -> ("description", `String d) :: fields | None -> fields in
    let fields = match t.mime_type with Some m -> ("mimeType", `String m) :: fields | None -> fields in
    let fields = match t.annotations with Some a -> ("annotations", Annotations.yojson_of_t a) :: fields | None -> fields in
    `Assoc fields

  let t_of_yojson = function
    | `Assoc fields ->
      let uri_template = match List.assoc "uriTemplate" fields with `String s -> s | _ -> failwith "bad uriTemplate" in
      let name = match List.assoc "name" fields with `String s -> s | _ -> failwith "bad name" in
      let description = match List.assoc_opt "description" fields with Some (`String s) -> Some s | _ -> None in
      let mime_type = match List.assoc_opt "mimeType" fields with Some (`String s) -> Some s | _ -> None in
      let annotations = match List.assoc_opt "annotations" fields with Some j -> Some (Annotations.t_of_yojson j) | None -> None in
      { uri_template; name; description; mime_type; annotations }
    | _ -> failwith "resource template must be object"
end

(* ── Prompts ─────────────────────────────────────────────────── *)

(** An argument accepted by a prompt template. *)
module Prompt_argument = struct
  type t = {
    name : string;
    description : string option;
    required : bool option;
  }

  let yojson_of_t t =
    let fields = [("name", `String t.name)] in
    let fields = match t.description with Some d -> ("description", `String d) :: fields | None -> fields in
    let fields = match t.required with Some r -> ("required", `Bool r) :: fields | None -> fields in
    `Assoc fields

  let t_of_yojson = function
    | `Assoc fields ->
      let name = match List.assoc "name" fields with `String s -> s | _ -> failwith "bad name" in
      let description = match List.assoc_opt "description" fields with Some (`String s) -> Some s | _ -> None in
      let required = match List.assoc_opt "required" fields with Some (`Bool b) -> Some b | _ -> None in
      { name; description; required }
    | _ -> failwith "prompt argument must be object"
end

(** A prompt template exposed by an MCP server. *)
module Prompt = struct
  type t = {
    name : string;
    description : string option;
    arguments : Prompt_argument.t list option;
  }

  let yojson_of_t t =
    let fields = [("name", `String t.name)] in
    let fields = match t.description with Some d -> ("description", `String d) :: fields | None -> fields in
    let fields = match t.arguments with
      | Some args -> ("arguments", `List (List.map Prompt_argument.yojson_of_t args)) :: fields
      | None -> fields
    in
    `Assoc fields

  let t_of_yojson = function
    | `Assoc fields ->
      let name = match List.assoc "name" fields with `String s -> s | _ -> failwith "bad name" in
      let description = match List.assoc_opt "description" fields with Some (`String s) -> Some s | _ -> None in
      let arguments = match List.assoc_opt "arguments" fields with
        | Some (`List items) -> Some (List.map Prompt_argument.t_of_yojson items)
        | _ -> None
      in
      { name; description; arguments }
    | _ -> failwith "prompt must be object"
end

(** A message within a prompt response. *)
module Prompt_message = struct
  type t = { role : string; content : Content.t }

  let yojson_of_t t =
    `Assoc [("role", `String t.role); ("content", Content.yojson_of_t t.content)]

  let t_of_yojson = function
    | `Assoc fields ->
      let role = match List.assoc "role" fields with `String s -> s | _ -> failwith "bad role" in
      let content = Content.t_of_yojson (List.assoc "content" fields) in
      { role; content }
    | _ -> failwith "prompt message must be object"
end

(** Result of a [prompts/get] request. *)
module Prompt_get_result = struct
  type t = {
    description : string option;
    messages : Prompt_message.t list;
    meta : json option;
  }

  let yojson_of_t t =
    let fields = [("messages", `List (List.map Prompt_message.yojson_of_t t.messages))] in
    let fields = match t.description with Some d -> ("description", `String d) :: fields | None -> fields in
    let fields = match t.meta with Some m -> ("_meta", m) :: fields | None -> fields in
    `Assoc fields

  let t_of_yojson = function
    | `Assoc fields ->
      let description = match List.assoc_opt "description" fields with Some (`String s) -> Some s | _ -> None in
      let messages = match List.assoc "messages" fields with
        | `List items -> List.map Prompt_message.t_of_yojson items
        | _ -> failwith "messages must be array"
      in
      let meta = List.assoc_opt "_meta" fields in
      { description; messages; meta }
    | _ -> failwith "prompt get result must be object"
end

(* ── Progress ────────────────────────────────────────────────── *)

(** Progress notification parameters.

    Sent during long-running operations. The [token] links back to
    the [progressToken] from the original request's [_meta].
    [progress] MUST increase with each notification. *)
module Progress = struct
  type t = {
    token : Id.t;
    progress : float;
    total : float option;
    message : string option;
  }

  let yojson_of_notification p =
    let params = [
      ("progressToken", Id.yojson_of_t p.token);
      ("progress", `Float p.progress);
    ] in
    let params = match p.total with Some t -> ("total", `Float t) :: params | None -> params in
    let params = match p.message with Some m -> ("message", `String m) :: params | None -> params in
    `Assoc [
      ("jsonrpc", `String "2.0");
      ("method", `String "notifications/progress");
      ("params", `Assoc params);
    ]
end

(* ── Logging ─────────────────────────────────────────────────── *)

(** Syslog severity levels (RFC 5424). *)
module Logging_level = struct
  type t = Debug | Info | Notice | Warning | Error | Critical | Alert | Emergency

  let to_string = function
    | Debug -> "debug" | Info -> "info" | Notice -> "notice"
    | Warning -> "warning" | Error -> "error" | Critical -> "critical"
    | Alert -> "alert" | Emergency -> "emergency"

  let of_string = function
    | "debug" -> Debug | "info" -> Info | "notice" -> Notice
    | "warning" -> Warning | "error" -> Error | "critical" -> Critical
    | "alert" -> Alert | "emergency" -> Emergency
    | s -> failwith (Printf.sprintf "unknown log level: %s" s)

  let to_int = function
    | Debug -> 7 | Info -> 6 | Notice -> 5 | Warning -> 4
    | Error -> 3 | Critical -> 2 | Alert -> 1 | Emergency -> 0

  let yojson_of_t t = `String (to_string t)
  let t_of_yojson = function
    | `String s -> of_string s
    | _ -> failwith "log level must be string"
end

(** Log message notification parameters. *)
module Logging = struct
  type t = {
    level : Logging_level.t;
    logger : string option;
    data : json;
  }

  let yojson_of_notification l =
    let params = [
      ("level", Logging_level.yojson_of_t l.level);
      ("data", l.data);
    ] in
    let params = match l.logger with Some lg -> ("logger", `String lg) :: params | None -> params in
    `Assoc [
      ("jsonrpc", `String "2.0");
      ("method", `String "notifications/message");
      ("params", `Assoc params);
    ]
end

(* ── Completion ──────────────────────────────────────────────── *)

(** A reference to a prompt or resource for argument completion. *)
module Completion_ref = struct
  type t =
    | Prompt_ref of { name : string }
    | Resource_ref of { uri : string }

  let t_of_yojson = function
    | `Assoc fields ->
      (match List.assoc_opt "type" fields with
       | Some (`String "ref/prompt") ->
         let name = match List.assoc "name" fields with `String s -> s | _ -> failwith "bad name" in
         Prompt_ref { name }
       | Some (`String "ref/resource") ->
         let uri = match List.assoc "uri" fields with `String s -> s | _ -> failwith "bad uri" in
         Resource_ref { uri }
       | _ -> failwith "unknown ref type")
    | _ -> failwith "ref must be object"
end

(** An argument being completed. *)
module Completion_arg = struct
  type t = { name : string; value : string }

  let t_of_yojson = function
    | `Assoc fields ->
      let name = match List.assoc "name" fields with `String s -> s | _ -> failwith "bad name" in
      let value = match List.assoc "value" fields with `String s -> s | _ -> failwith "bad value" in
      { name; value }
    | _ -> failwith "argument must be object"
end

(** Completion suggestions returned by the server. *)
module Completion_result = struct
  type t = {
    values : string list;
    total : int option;
    has_more : bool option;
  }

  let yojson_of_t t =
    let fields = [("values", `List (List.map (fun s -> `String s) t.values))] in
    let fields = match t.total with Some n -> ("total", `Int n) :: fields | None -> fields in
    let fields = match t.has_more with Some b -> ("hasMore", `Bool b) :: fields | None -> fields in
    `Assoc [("completion", `Assoc fields)]
end

(* ── Sampling ────────────────────────────────────────────────── *)

(** Model selection hint. *)
module Model_hint = struct
  type t = { name : string }

  let yojson_of_t t = `Assoc [("name", `String t.name)]
  let t_of_yojson = function
    | `Assoc fields ->
      let name = match List.assoc "name" fields with `String s -> s | _ -> failwith "bad name" in
      { name }
    | _ -> failwith "model hint must be object"
end

(** Model selection preferences. *)
module Model_preferences = struct
  type t = {
    hints : Model_hint.t list option;
    cost_priority : float option;
    speed_priority : float option;
    intelligence_priority : float option;
  }

  let yojson_of_t t =
    let fields = [] in
    let fields = match t.hints with
      | Some h -> ("hints", `List (List.map Model_hint.yojson_of_t h)) :: fields | None -> fields in
    let fields = match t.cost_priority with Some v -> ("costPriority", `Float v) :: fields | None -> fields in
    let fields = match t.speed_priority with Some v -> ("speedPriority", `Float v) :: fields | None -> fields in
    let fields = match t.intelligence_priority with Some v -> ("intelligencePriority", `Float v) :: fields | None -> fields in
    `Assoc fields

  let get_float key fields =
    match List.assoc_opt key fields with Some (`Float f) -> Some f | Some (`Int i) -> Some (Float.of_int i) | _ -> None

  let t_of_yojson = function
    | `Assoc fields ->
      let hints = match List.assoc_opt "hints" fields with
        | Some (`List items) -> Some (List.map Model_hint.t_of_yojson items)
        | _ -> None in
      let cost_priority = get_float "costPriority" fields in
      let speed_priority = get_float "speedPriority" fields in
      let intelligence_priority = get_float "intelligencePriority" fields in
      { hints; cost_priority; speed_priority; intelligence_priority }
    | _ -> failwith "model preferences must be object"
end

(** Parameters for [sampling/createMessage] (server → client). *)
module Sampling_params = struct
  type t = {
    messages : Prompt_message.t list;
    model_preferences : Model_preferences.t option;
    system_prompt : string option;
    max_tokens : int;
  }

  let yojson_of_t t =
    let fields = [
      ("messages", `List (List.map Prompt_message.yojson_of_t t.messages));
      ("maxTokens", `Int t.max_tokens);
    ] in
    let fields = match t.model_preferences with
      | Some mp -> ("modelPreferences", Model_preferences.yojson_of_t mp) :: fields | None -> fields in
    let fields = match t.system_prompt with
      | Some sp -> ("systemPrompt", `String sp) :: fields | None -> fields in
    `Assoc fields

  let t_of_yojson = function
    | `Assoc fields ->
      let messages = match List.assoc "messages" fields with
        | `List items -> List.map Prompt_message.t_of_yojson items
        | _ -> failwith "messages must be array"
      in
      let model_preferences = match List.assoc_opt "modelPreferences" fields with
        | Some j -> Some (Model_preferences.t_of_yojson j) | None -> None in
      let system_prompt = match List.assoc_opt "systemPrompt" fields with
        | Some (`String s) -> Some s | _ -> None in
      let max_tokens = match List.assoc "maxTokens" fields with
        | `Int i -> i | _ -> failwith "maxTokens must be int" in
      { messages; model_preferences; system_prompt; max_tokens }
    | _ -> failwith "sampling params must be object"
end

(** Result of [sampling/createMessage]. *)
module Sampling_result = struct
  type t = {
    role : string;
    content : Content.t;
    model : string;
    stop_reason : string option;
  }

  let t_of_yojson = function
    | `Assoc fields ->
      let role = match List.assoc "role" fields with `String s -> s | _ -> failwith "bad role" in
      let content = Content.t_of_yojson (List.assoc "content" fields) in
      let model = match List.assoc "model" fields with `String s -> s | _ -> failwith "bad model" in
      let stop_reason = match List.assoc_opt "stopReason" fields with Some (`String s) -> Some s | _ -> None in
      { role; content; model; stop_reason }
    | _ -> failwith "sampling result must be object"
end

(* ── Roots ───────────────────────────────────────────────────── *)

(** A filesystem root exposed by the client. *)
module Root = struct
  type t = {
    uri : string;
    name : string option;
  }

  let t_of_yojson = function
    | `Assoc fields ->
      let uri = match List.assoc "uri" fields with `String s -> s | _ -> failwith "bad uri" in
      let name = match List.assoc_opt "name" fields with Some (`String s) -> Some s | _ -> None in
      { uri; name }
    | _ -> failwith "root must be object"
end

(* ── Server metadata ─────────────────────────────────────────── *)

(** Server identity reported during initialization. *)
module Server_info = struct
  type t = {
    name : string;
    version : string;
  } [@@deriving yojson]
end

(** Server capabilities declared during initialization. *)
module Capabilities = struct
  module Tools = struct
    type t = { list_changed : bool option; [@yojson.option] [@key "listChanged"] } [@@deriving yojson]
  end

  module Resources = struct
    type t = {
      list_changed : bool option; [@yojson.option] [@key "listChanged"]
      subscribe : bool option; [@yojson.option]
    } [@@deriving yojson]
  end

  module Prompts = struct
    type t = { list_changed : bool option; [@yojson.option] [@key "listChanged"] } [@@deriving yojson]
  end

  type t = {
    tools : Tools.t option; [@yojson.option]
    resources : Resources.t option; [@yojson.option]
    prompts : Prompts.t option; [@yojson.option]
    logging : json option; [@yojson.option]
    completions : json option; [@yojson.option]
  } [@@deriving yojson]
end
