(* Tests for mcp-protocol: types, codec, JSON roundtrip *)

open Mcp_protocol

(* ══════════════════════════════════════════════════════════════ *)
(* Id                                                            *)
(* ══════════════════════════════════════════════════════════════ *)

(* Happy path *)
let test_id_int_roundtrip () =
  let id = Id.Int 42 in
  Alcotest.(check bool) "int" true (Id.t_of_yojson (Id.yojson_of_t id) = id)

let test_id_string_roundtrip () =
  let id = Id.String "abc-123" in
  Alcotest.(check bool) "string" true (Id.t_of_yojson (Id.yojson_of_t id) = id)

let test_id_null_encode () =
  match Id.yojson_of_t Id.Null with `Null -> () | _ -> Alcotest.fail "expected null"

(* Negative *)
let test_id_invalid_bool () =
  match Id.t_of_yojson (`Bool true) with exception _ -> () | _ -> Alcotest.fail "reject bool"

let test_id_invalid_float () =
  match Id.t_of_yojson (`Float 1.5) with exception _ -> () | _ -> Alcotest.fail "reject float"

let test_id_invalid_array () =
  match Id.t_of_yojson (`List []) with exception _ -> () | _ -> Alcotest.fail "reject array"

(* Boundary *)
let test_id_zero () =
  Alcotest.(check bool) "zero" true (Id.t_of_yojson (`Int 0) = Id.Int 0)

let test_id_negative () =
  Alcotest.(check bool) "neg" true (Id.t_of_yojson (`Int (-1)) = Id.Int (-1))

let test_id_empty_string () =
  Alcotest.(check bool) "empty" true (Id.t_of_yojson (`String "") = Id.String "")

(* Equivalence: int vs string *)
let test_id_int_json () =
  match Id.yojson_of_t (Id.Int 1) with `Int 1 -> () | _ -> Alcotest.fail "expected int json"

let test_id_string_json () =
  match Id.yojson_of_t (Id.String "x") with `String "x" -> () | _ -> Alcotest.fail "expected string json"

(* Idempotency *)
let test_id_idempotent () =
  let id = Id.Int 99 in
  let j1 = Id.yojson_of_t id |> Yojson.Safe.to_string in
  let j2 = Id.yojson_of_t id |> Yojson.Safe.to_string in
  Alcotest.(check string) "same" j1 j2

(* ══════════════════════════════════════════════════════════════ *)
(* Error                                                         *)
(* ══════════════════════════════════════════════════════════════ *)

(* Happy path *)
let test_error_roundtrip () =
  let e = Error.make ~code:(-32601) ~message:"Method not found" () in
  let e' = Error.t_of_yojson (Error.yojson_of_t e) in
  Alcotest.(check int) "code" e.code e'.code;
  Alcotest.(check string) "msg" e.message e'.message

let test_error_with_data () =
  let data = `Assoc [("detail", `String "x")] in
  let e = Error.make ~code:(-32602) ~message:"Invalid" ~data () in
  let e' = Error.t_of_yojson (Error.yojson_of_t e) in
  Alcotest.(check bool) "has data" true (Option.is_some e'.data)

(* Negative *)
let test_error_invalid_json () =
  match Error.t_of_yojson (`String "nope") with exception _ -> () | _ -> Alcotest.fail "reject"

(* Boundary *)
let test_error_empty_message () =
  let e = Error.make ~code:0 ~message:"" () in
  let e' = Error.t_of_yojson (Error.yojson_of_t e) in
  Alcotest.(check string) "empty" "" e'.message

(* Invariant: constructors produce correct codes *)
let test_error_constructors () =
  Alcotest.(check int) "parse" (-32700) (Error.parse_error "x").code;
  Alcotest.(check int) "invalid_req" (-32600) (Error.invalid_request "x").code;
  Alcotest.(check int) "method" (-32601) (Error.method_not_found "x").code;
  Alcotest.(check int) "params" (-32602) (Error.invalid_params "x").code;
  Alcotest.(check int) "internal" (-32603) (Error.internal_error "x").code

(* Invariant: data omitted when None *)
let test_error_no_data_omitted () =
  match Error.yojson_of_t (Error.make ~code:0 ~message:"" ()) with
  | `Assoc fields -> Alcotest.(check bool) "no data" false (List.mem_assoc "data" fields)
  | _ -> Alcotest.fail "object"

(* Invariant: json format *)
let test_error_json_format () =
  match Error.yojson_of_t (Error.make ~code:(-32601) ~message:"x" ()) with
  | `Assoc fields ->
    Alcotest.(check bool) "code" true (List.mem_assoc "code" fields);
    Alcotest.(check bool) "message" true (List.mem_assoc "message" fields)
  | _ -> Alcotest.fail "object"

(* Idempotency *)
let test_error_idempotent () =
  let e = Error.make ~code:(-32601) ~message:"test" () in
  let j1 = Error.yojson_of_t e |> Yojson.Safe.to_string in
  let j2 = Error.yojson_of_t e |> Yojson.Safe.to_string in
  Alcotest.(check string) "same" j1 j2

(* ══════════════════════════════════════════════════════════════ *)
(* Annotations                                                   *)
(* ══════════════════════════════════════════════════════════════ *)

let test_annotations_roundtrip () =
  let a = { Annotations.audience = Some ["user"; "assistant"]; priority = Some 0.7 } in
  let a' = Annotations.t_of_yojson (Annotations.yojson_of_t a) in
  Alcotest.(check (option (list string))) "audience" (Some ["user"; "assistant"]) a'.audience;
  Alcotest.(check bool) "priority" true (Option.is_some a'.priority)

let test_annotations_audience_only () =
  let a = { Annotations.audience = Some ["user"]; priority = None } in
  let a' = Annotations.t_of_yojson (Annotations.yojson_of_t a) in
  Alcotest.(check bool) "no priority" true (Option.is_none a'.priority)

let test_annotations_priority_only () =
  let a = { Annotations.audience = None; priority = Some 0.5 } in
  let a' = Annotations.t_of_yojson (Annotations.yojson_of_t a) in
  Alcotest.(check bool) "no audience" true (Option.is_none a'.audience)

let test_annotations_from_empty () =
  let a = Annotations.t_of_yojson (Yojson.Safe.from_string "{}") in
  Alcotest.(check bool) "no audience" true (Option.is_none a.audience);
  Alcotest.(check bool) "no priority" true (Option.is_none a.priority)

let test_annotations_priority_zero () =
  let a = { Annotations.audience = None; priority = Some 0.0 } in
  match (Annotations.t_of_yojson (Annotations.yojson_of_t a)).priority with
  | Some p -> Alcotest.(check bool) "zero" true (Float.equal p 0.0)
  | None -> Alcotest.fail "expected priority"

let test_annotations_priority_one () =
  let a = { Annotations.audience = None; priority = Some 1.0 } in
  match (Annotations.t_of_yojson (Annotations.yojson_of_t a)).priority with
  | Some p -> Alcotest.(check bool) "one" true (Float.equal p 1.0)
  | None -> Alcotest.fail "expected priority"

let test_annotations_empty_audience () =
  let a = { Annotations.audience = Some []; priority = None } in
  let a' = Annotations.t_of_yojson (Annotations.yojson_of_t a) in
  Alcotest.(check (option (list string))) "empty" (Some []) a'.audience

let test_annotations_idempotent () =
  let a = { Annotations.audience = Some ["user"]; priority = Some 0.5 } in
  let j1 = Annotations.yojson_of_t a |> Yojson.Safe.to_string in
  let j2 = Annotations.yojson_of_t a |> Yojson.Safe.to_string in
  Alcotest.(check string) "same" j1 j2

(* ══════════════════════════════════════════════════════════════ *)
(* Content                                                       *)
(* ══════════════════════════════════════════════════════════════ *)

(* Happy path *)
let test_content_text_roundtrip () =
  match Content.t_of_yojson (Content.yojson_of_t (Content.text "hello")) with
  | Content.Text { text; _ } -> Alcotest.(check string) "text" "hello" text
  | _ -> Alcotest.fail "expected Text"

let test_content_image_roundtrip () =
  match Content.t_of_yojson (Content.yojson_of_t (Content.image ~data:"b64" ~mime_type:"image/png")) with
  | Content.Image { data; mime_type; _ } ->
    Alcotest.(check string) "data" "b64" data;
    Alcotest.(check string) "mime" "image/png" mime_type
  | _ -> Alcotest.fail "expected Image"

let test_content_audio_roundtrip () =
  match Content.t_of_yojson (Content.yojson_of_t (Content.audio ~data:"wav" ~mime_type:"audio/wav")) with
  | Content.Audio { data; mime_type; _ } ->
    Alcotest.(check string) "data" "wav" data;
    Alcotest.(check string) "mime" "audio/wav" mime_type
  | _ -> Alcotest.fail "expected Audio"

let test_content_resource () =
  let json = Yojson.Safe.from_string
    {|{"type":"resource","resource":{"uri":"file:///a","mimeType":"text/plain","text":"x"}}|}
  in
  match Content.t_of_yojson json with
  | Content.Resource { resource; _ } ->
    (match resource with `Assoc fields ->
      (match List.assoc_opt "uri" fields with Some (`String "file:///a") -> () | _ -> Alcotest.fail "uri")
     | _ -> Alcotest.fail "object")
  | _ -> Alcotest.fail "expected Resource"

(* With annotations *)
let test_content_text_with_annotations () =
  let json = Yojson.Safe.from_string
    {|{"type":"text","text":"hi","annotations":{"audience":["user"],"priority":0.8}}|}
  in
  match Content.t_of_yojson json with
  | Content.Text { text; annotations = Some a } ->
    Alcotest.(check string) "text" "hi" text;
    Alcotest.(check (option (list string))) "audience" (Some ["user"]) a.audience
  | _ -> Alcotest.fail "expected annotated Text"

let test_content_image_with_annotations () =
  let json = Yojson.Safe.from_string
    {|{"type":"image","data":"x","mimeType":"image/png","annotations":{"priority":0.5}}|}
  in
  match Content.t_of_yojson json with
  | Content.Image { annotations = Some a; _ } ->
    Alcotest.(check bool) "priority" true (Option.is_some a.priority)
  | _ -> Alcotest.fail "expected annotated Image"

(* Backward compat: no annotations *)
let test_content_no_annotations () =
  match Content.t_of_yojson (Yojson.Safe.from_string {|{"type":"text","text":"x"}|}) with
  | Content.Text { annotations = None; _ } -> ()
  | _ -> Alcotest.fail "expected None annotations"

(* Negative *)
let test_content_unknown_type () =
  match Content.t_of_yojson (`Assoc [("type", `String "video")]) with
  | exception _ -> () | _ -> Alcotest.fail "reject unknown"

(* Boundary *)
let test_content_empty_text () =
  match Content.t_of_yojson (Content.yojson_of_t (Content.text "")) with
  | Content.Text { text; _ } -> Alcotest.(check string) "empty" "" text
  | _ -> Alcotest.fail "expected Text"

(* Invariant: type field present *)
let test_content_has_type () =
  match Content.yojson_of_t (Content.text "x") with
  | `Assoc fields ->
    (match List.assoc_opt "type" fields with Some (`String "text") -> () | _ -> Alcotest.fail "type")
  | _ -> Alcotest.fail "object"

(* Invariant: annotations omitted when None *)
let test_content_annotations_omitted () =
  match Content.yojson_of_t (Content.text "x") with
  | `Assoc fields -> Alcotest.(check bool) "no ann" false (List.mem_assoc "annotations" fields)
  | _ -> Alcotest.fail "object"

(* Annotations roundtrip through content *)
let test_content_annotations_roundtrip () =
  let json = Yojson.Safe.from_string
    {|{"type":"text","text":"hi","annotations":{"audience":["assistant"]}}|}
  in
  let c' = Content.t_of_yojson (Content.yojson_of_t (Content.t_of_yojson json)) in
  match c' with
  | Content.Text { annotations = Some a; _ } ->
    Alcotest.(check (option (list string))) "preserved" (Some ["assistant"]) a.audience
  | _ -> Alcotest.fail "expected annotations"

(* Idempotency *)
let test_content_idempotent () =
  let c = Content.text "x" in
  let j1 = Content.yojson_of_t c |> Yojson.Safe.to_string in
  let j2 = Content.yojson_of_t c |> Yojson.Safe.to_string in
  Alcotest.(check string) "same" j1 j2

(* ══════════════════════════════════════════════════════════════ *)
(* Tool                                                          *)
(* ══════════════════════════════════════════════════════════════ *)

let schema = Yojson.Safe.from_string {|{"type":"object","properties":{"q":{"type":"string"}},"required":["q"]}|}

let test_tool_roundtrip () =
  let t = { Tool.name = "search"; description = Some "Find"; input_schema = schema; annotations = None } in
  let t' = Tool.t_of_yojson (Tool.yojson_of_t t) in
  Alcotest.(check string) "name" "search" t'.name;
  Alcotest.(check bool) "desc" true (Option.is_some t'.description)

let test_tool_no_description () =
  let t = { Tool.name = "x"; description = None; input_schema = `Assoc []; annotations = None } in
  let t' = Tool.t_of_yojson (Tool.yojson_of_t t) in
  Alcotest.(check bool) "no desc" true (Option.is_none t'.description)

let test_tool_camelcase () =
  let t = { Tool.name = "x"; description = None; input_schema = schema; annotations = None } in
  match Tool.yojson_of_t t with
  | `Assoc fields ->
    Alcotest.(check bool) "inputSchema" true (List.mem_assoc "inputSchema" fields);
    Alcotest.(check bool) "name" true (List.mem_assoc "name" fields)
  | _ -> Alcotest.fail "object"

let test_tool_with_annotations () =
  let ann = { Tool_annotations.title = Some "My Tool";
              read_only_hint = Some true; destructive_hint = None;
              idempotent_hint = None; open_world_hint = None } in
  let t = { Tool.name = "x"; description = None; input_schema = `Assoc []; annotations = Some ann } in
  let t' = Tool.t_of_yojson (Tool.yojson_of_t t) in
  match t'.annotations with
  | Some a -> Alcotest.(check (option string)) "title" (Some "My Tool") a.title
  | None -> Alcotest.fail "expected annotations"

(* ══════════════════════════════════════════════════════════════ *)
(* CallToolResult                                                *)
(* ══════════════════════════════════════════════════════════════ *)

let test_result_success () =
  let r = { Call_tool_result.content = [Content.text "ok"]; is_error = false; meta = None } in
  let r' = Call_tool_result.t_of_yojson (Call_tool_result.yojson_of_t r) in
  Alcotest.(check bool) "not error" false r'.is_error;
  Alcotest.(check int) "1 content" 1 (List.length r'.content)

let test_result_error () =
  let r = { Call_tool_result.content = [Content.text "fail"]; is_error = true; meta = None } in
  let r' = Call_tool_result.t_of_yojson (Call_tool_result.yojson_of_t r) in
  Alcotest.(check bool) "is error" true r'.is_error

let test_result_no_is_error_means_false () =
  let json = `Assoc [("content", `List [`Assoc [("type", `String "text"); ("text", `String "x")]])] in
  let r = Call_tool_result.t_of_yojson json in
  Alcotest.(check bool) "default false" false r.is_error

let test_result_error_preserves_content () =
  let r = { Call_tool_result.content = [Content.text "msg"]; is_error = true; meta = None } in
  match List.hd (Call_tool_result.t_of_yojson (Call_tool_result.yojson_of_t r)).content with
  | Content.Text { text; _ } -> Alcotest.(check string) "preserved" "msg" text
  | _ -> Alcotest.fail "expected Text"

let test_result_empty_content () =
  let r = { Call_tool_result.content = []; is_error = false; meta = None } in
  let r' = Call_tool_result.t_of_yojson (Call_tool_result.yojson_of_t r) in
  Alcotest.(check int) "0" 0 (List.length r'.content)

let test_result_with_meta () =
  let meta = `Assoc [("trace", `String "abc")] in
  let r = { Call_tool_result.content = []; is_error = false; meta = Some meta } in
  match Call_tool_result.yojson_of_t r with
  | `Assoc fields ->
    Alcotest.(check bool) "_meta" true (List.mem_assoc "_meta" fields);
    Alcotest.(check bool) "no meta" false (List.mem_assoc "meta" fields)
  | _ -> Alcotest.fail "object"

let test_result_no_meta_compat () =
  let json = `Assoc [("content", `List [])] in
  Alcotest.(check bool) "none" true (Option.is_none (Call_tool_result.t_of_yojson json).meta)

let test_result_meta_omitted () =
  let r = { Call_tool_result.content = []; is_error = false; meta = None } in
  match Call_tool_result.yojson_of_t r with
  | `Assoc fields -> Alcotest.(check bool) "no _meta" false (List.mem_assoc "_meta" fields)
  | _ -> Alcotest.fail "object"

let test_result_meta_roundtrip () =
  let meta = `Assoc [("x", `Int 42)] in
  let r = { Call_tool_result.content = []; is_error = false; meta = Some meta } in
  let r' = Call_tool_result.t_of_yojson (Call_tool_result.yojson_of_t r) in
  Alcotest.(check (option string)) "meta" (Some (Yojson.Safe.to_string meta))
    (Option.map Yojson.Safe.to_string r'.meta)

(* ══════════════════════════════════════════════════════════════ *)
(* Resource                                                      *)
(* ══════════════════════════════════════════════════════════════ *)

let test_resource_roundtrip () =
  let r = { Resource.uri = "file:///a"; name = "a"; description = Some "desc"; mime_type = Some "text/plain" } in
  let r' = Resource.t_of_yojson (Resource.yojson_of_t r) in
  Alcotest.(check string) "uri" "file:///a" r'.uri;
  Alcotest.(check string) "name" "a" r'.name;
  Alcotest.(check (option string)) "desc" (Some "desc") r'.description;
  Alcotest.(check (option string)) "mime" (Some "text/plain") r'.mime_type

let test_resource_minimal () =
  let r = { Resource.uri = "x"; name = "y"; description = None; mime_type = None } in
  let r' = Resource.t_of_yojson (Resource.yojson_of_t r) in
  Alcotest.(check bool) "no desc" true (Option.is_none r'.description);
  Alcotest.(check bool) "no mime" true (Option.is_none r'.mime_type)

let test_resource_camelcase () =
  let r = { Resource.uri = "x"; name = "y"; description = None; mime_type = Some "text/plain" } in
  match Resource.yojson_of_t r with
  | `Assoc fields -> Alcotest.(check bool) "mimeType" true (List.mem_assoc "mimeType" fields)
  | _ -> Alcotest.fail "object"

let test_resource_invalid () =
  match Resource.t_of_yojson (`String "nope") with exception _ -> () | _ -> Alcotest.fail "reject"

let test_resource_idempotent () =
  let r = { Resource.uri = "x"; name = "y"; description = None; mime_type = None } in
  let j1 = Resource.yojson_of_t r |> Yojson.Safe.to_string in
  let j2 = Resource.yojson_of_t r |> Yojson.Safe.to_string in
  Alcotest.(check string) "same" j1 j2

(* ── ResourceContents ──────────────────────────────────────── *)

let test_rc_text () =
  let rc = Resource_contents.text ~uri:"file:///a" ~mime_type:"text/plain" "hello" in
  match Resource_contents.t_of_yojson (Resource_contents.yojson_of_t rc) with
  | Resource_contents.Text { uri; text; _ } ->
    Alcotest.(check string) "uri" "file:///a" uri;
    Alcotest.(check string) "text" "hello" text
  | _ -> Alcotest.fail "expected Text"

let test_rc_blob () =
  let rc = Resource_contents.blob ~uri:"file:///b" "b64data" in
  match Resource_contents.t_of_yojson (Resource_contents.yojson_of_t rc) with
  | Resource_contents.Blob { uri; blob; _ } ->
    Alcotest.(check string) "uri" "file:///b" uri;
    Alcotest.(check string) "blob" "b64data" blob
  | _ -> Alcotest.fail "expected Blob"

(* ── ResourceTemplate ──────────────────────────────────────── *)

let test_rt_roundtrip () =
  let t = { Resource_template.uri_template = "file:///{path}"; name = "Files";
            description = Some "Project files"; mime_type = Some "application/octet-stream" } in
  let t' = Resource_template.t_of_yojson (Resource_template.yojson_of_t t) in
  Alcotest.(check string) "template" "file:///{path}" t'.uri_template;
  Alcotest.(check string) "name" "Files" t'.name

let test_rt_minimal () =
  let t = { Resource_template.uri_template = "{x}"; name = "x"; description = None; mime_type = None } in
  let t' = Resource_template.t_of_yojson (Resource_template.yojson_of_t t) in
  Alcotest.(check bool) "no desc" true (Option.is_none t'.description)

let test_rt_camelcase () =
  let t = { Resource_template.uri_template = "{x}"; name = "x"; description = None; mime_type = None } in
  match Resource_template.yojson_of_t t with
  | `Assoc fields -> Alcotest.(check bool) "uriTemplate" true (List.mem_assoc "uriTemplate" fields)
  | _ -> Alcotest.fail "object"

(* ══════════════════════════════════════════════════════════════ *)
(* Prompt                                                        *)
(* ══════════════════════════════════════════════════════════════ *)

let test_prompt_roundtrip () =
  let p = { Prompt.name = "review"; description = Some "Code review";
            arguments = Some [{ Prompt_argument.name = "lang"; description = Some "Language"; required = Some true }] } in
  let p' = Prompt.t_of_yojson (Prompt.yojson_of_t p) in
  Alcotest.(check string) "name" "review" p'.name;
  Alcotest.(check bool) "has args" true (Option.is_some p'.arguments)

let test_prompt_minimal () =
  let p = { Prompt.name = "x"; description = None; arguments = None } in
  let p' = Prompt.t_of_yojson (Prompt.yojson_of_t p) in
  Alcotest.(check bool) "no desc" true (Option.is_none p'.description);
  Alcotest.(check bool) "no args" true (Option.is_none p'.arguments)

let test_prompt_invalid () =
  match Prompt.t_of_yojson (`String "x") with exception _ -> () | _ -> Alcotest.fail "reject"

let test_prompt_idempotent () =
  let p = { Prompt.name = "x"; description = None; arguments = None } in
  let j1 = Prompt.yojson_of_t p |> Yojson.Safe.to_string in
  let j2 = Prompt.yojson_of_t p |> Yojson.Safe.to_string in
  Alcotest.(check string) "same" j1 j2

let test_prompt_message_roundtrip () =
  let m = { Prompt_message.role = "user"; content = Content.text "hi" } in
  let m' = Prompt_message.t_of_yojson (Prompt_message.yojson_of_t m) in
  Alcotest.(check string) "role" "user" m'.role

let test_prompt_message_user () =
  let m = { Prompt_message.role = "user"; content = Content.text "x" } in
  match Prompt_message.yojson_of_t m with
  | `Assoc fields ->
    (match List.assoc_opt "role" fields with Some (`String "user") -> () | _ -> Alcotest.fail "role")
  | _ -> Alcotest.fail "object"

let test_prompt_message_assistant () =
  let m = { Prompt_message.role = "assistant"; content = Content.text "x" } in
  match Prompt_message.yojson_of_t m with
  | `Assoc fields ->
    (match List.assoc_opt "role" fields with Some (`String "assistant") -> () | _ -> Alcotest.fail "role")
  | _ -> Alcotest.fail "object"

let test_prompt_argument_required () =
  let a = { Prompt_argument.name = "x"; description = None; required = Some true } in
  let a' = Prompt_argument.t_of_yojson (Prompt_argument.yojson_of_t a) in
  Alcotest.(check (option bool)) "required" (Some true) a'.required

let test_prompt_get_result_with_meta () =
  let r = { Prompt_get_result.description = None;
            messages = [{ Prompt_message.role = "user"; content = Content.text "hi" }];
            meta = Some (`Assoc [("src", `String "cache")]) } in
  match Prompt_get_result.yojson_of_t r with
  | `Assoc fields -> Alcotest.(check bool) "_meta" true (List.mem_assoc "_meta" fields)
  | _ -> Alcotest.fail "object"

(* ══════════════════════════════════════════════════════════════ *)
(* Progress                                                      *)
(* ══════════════════════════════════════════════════════════════ *)

let test_progress_full () =
  let p = { Progress.token = Id.Int 1; progress = 50.0; total = Some 100.0; message = Some "half" } in
  match Progress.yojson_of_notification p with
  | `Assoc fields ->
    (match List.assoc_opt "method" fields with Some (`String "notifications/progress") -> () | _ -> Alcotest.fail "method");
    (match List.assoc_opt "params" fields with
     | Some (`Assoc pf) ->
       Alcotest.(check bool) "token" true (List.mem_assoc "progressToken" pf);
       Alcotest.(check bool) "progress" true (List.mem_assoc "progress" pf);
       Alcotest.(check bool) "total" true (List.mem_assoc "total" pf);
       Alcotest.(check bool) "message" true (List.mem_assoc "message" pf)
     | _ -> Alcotest.fail "params")
  | _ -> Alcotest.fail "object"

let test_progress_minimal () =
  let p = { Progress.token = Id.String "t"; progress = 0.0; total = None; message = None } in
  match Progress.yojson_of_notification p with
  | `Assoc fields ->
    (match List.assoc_opt "params" fields with
     | Some (`Assoc pf) ->
       Alcotest.(check bool) "no total" false (List.mem_assoc "total" pf);
       Alcotest.(check bool) "no msg" false (List.mem_assoc "message" pf)
     | _ -> Alcotest.fail "params")
  | _ -> Alcotest.fail "object"

let test_progress_has_jsonrpc () =
  let p = { Progress.token = Id.Int 1; progress = 0.0; total = None; message = None } in
  match Progress.yojson_of_notification p with
  | `Assoc fields ->
    (match List.assoc_opt "jsonrpc" fields with Some (`String "2.0") -> () | _ -> Alcotest.fail "jsonrpc")
  | _ -> Alcotest.fail "object"

let test_progress_idempotent () =
  let p = { Progress.token = Id.Int 5; progress = 1.0; total = Some 10.0; message = Some "x" } in
  let j1 = Progress.yojson_of_notification p |> Yojson.Safe.to_string in
  let j2 = Progress.yojson_of_notification p |> Yojson.Safe.to_string in
  Alcotest.(check string) "same" j1 j2

(* ══════════════════════════════════════════════════════════════ *)
(* Logging                                                       *)
(* ══════════════════════════════════════════════════════════════ *)

let test_logging_all_levels () =
  let levels = [Logging_level.Debug; Info; Notice; Warning; Error; Critical; Alert; Emergency] in
  List.iter (fun l ->
    Alcotest.(check bool) (Logging_level.to_string l) true
      (Logging_level.of_string (Logging_level.to_string l) = l)
  ) levels

let test_logging_invalid_level () =
  match Logging_level.of_string "bogus" with exception _ -> () | _ -> Alcotest.fail "reject"

let test_logging_level_order () =
  Alcotest.(check bool) "debug > emergency"
    true (Logging_level.to_int Logging_level.Debug > Logging_level.to_int Logging_level.Emergency)

let test_logging_encode () =
  let l = { Logging.level = Logging_level.Info; logger = Some "db"; data = `String "connected" } in
  match Logging.yojson_of_notification l with
  | `Assoc fields ->
    (match List.assoc_opt "method" fields with Some (`String "notifications/message") -> () | _ -> Alcotest.fail "method")
  | _ -> Alcotest.fail "object"

let test_logging_no_logger () =
  let l = { Logging.level = Logging_level.Error; logger = None; data = `Null } in
  match Logging.yojson_of_notification l with
  | `Assoc fields ->
    (match List.assoc_opt "params" fields with
     | Some (`Assoc pf) -> Alcotest.(check bool) "no logger" false (List.mem_assoc "logger" pf)
     | _ -> Alcotest.fail "params")
  | _ -> Alcotest.fail "object"

(* ══════════════════════════════════════════════════════════════ *)
(* Completion                                                    *)
(* ══════════════════════════════════════════════════════════════ *)

let test_completion_ref_prompt () =
  let json = Yojson.Safe.from_string {|{"type":"ref/prompt","name":"review"}|} in
  match Completion_ref.t_of_yojson json with
  | Completion_ref.Prompt_ref { name } -> Alcotest.(check string) "name" "review" name
  | _ -> Alcotest.fail "expected Prompt_ref"

let test_completion_ref_resource () =
  let json = Yojson.Safe.from_string {|{"type":"ref/resource","uri":"file:///a"}|} in
  match Completion_ref.t_of_yojson json with
  | Completion_ref.Resource_ref { uri } -> Alcotest.(check string) "uri" "file:///a" uri
  | _ -> Alcotest.fail "expected Resource_ref"

let test_completion_ref_unknown () =
  match Completion_ref.t_of_yojson (`Assoc [("type", `String "ref/unknown")]) with
  | exception _ -> () | _ -> Alcotest.fail "reject"

let test_completion_result_encode () =
  let r = { Completion_result.values = ["python"; "pytorch"]; total = Some 10; has_more = Some true } in
  match Completion_result.yojson_of_t r with
  | `Assoc fields ->
    (match List.assoc_opt "completion" fields with
     | Some (`Assoc cf) ->
       (match List.assoc_opt "values" cf with Some (`List l) -> Alcotest.(check int) "2 vals" 2 (List.length l) | _ -> Alcotest.fail "values");
       (match List.assoc_opt "hasMore" cf with Some (`Bool true) -> () | _ -> Alcotest.fail "hasMore")
     | _ -> Alcotest.fail "completion")
  | _ -> Alcotest.fail "object"

let test_completion_result_minimal () =
  let r = { Completion_result.values = []; total = None; has_more = None } in
  match Completion_result.yojson_of_t r with
  | `Assoc fields ->
    (match List.assoc_opt "completion" fields with
     | Some (`Assoc cf) ->
       Alcotest.(check bool) "no total" false (List.mem_assoc "total" cf);
       Alcotest.(check bool) "no hasMore" false (List.mem_assoc "hasMore" cf)
     | _ -> Alcotest.fail "completion")
  | _ -> Alcotest.fail "object"

(* ══════════════════════════════════════════════════════════════ *)
(* Capabilities                                                  *)
(* ══════════════════════════════════════════════════════════════ *)

let test_caps_full () =
  let c = { Capabilities.tools = Some { list_changed = Some true };
            resources = Some { list_changed = Some true; subscribe = Some true };
            prompts = Some { list_changed = Some false };
            logging = Some (`Assoc []); completions = Some (`Assoc []) } in
  let c' = Capabilities.t_of_yojson (Capabilities.yojson_of_t c) in
  Alcotest.(check bool) "tools" true (Option.is_some c'.tools);
  Alcotest.(check bool) "resources" true (Option.is_some c'.resources);
  Alcotest.(check bool) "prompts" true (Option.is_some c'.prompts);
  Alcotest.(check bool) "logging" true (Option.is_some c'.logging);
  Alcotest.(check bool) "completions" true (Option.is_some c'.completions)

let test_caps_tools_only () =
  let c = { Capabilities.tools = Some { list_changed = Some false };
            resources = None; prompts = None; logging = None; completions = None } in
  let c' = Capabilities.t_of_yojson (Capabilities.yojson_of_t c) in
  Alcotest.(check bool) "tools" true (Option.is_some c'.tools);
  Alcotest.(check bool) "no resources" true (Option.is_none c'.resources)

let test_caps_camelcase () =
  let c = { Capabilities.tools = Some { list_changed = Some true };
            resources = None; prompts = None; logging = None; completions = None } in
  match Capabilities.yojson_of_t c with
  | `Assoc fields ->
    (match List.assoc_opt "tools" fields with
     | Some (`Assoc tf) -> Alcotest.(check bool) "listChanged" true (List.mem_assoc "listChanged" tf)
     | _ -> Alcotest.fail "tools")
  | _ -> Alcotest.fail "object"

(* ══════════════════════════════════════════════════════════════ *)
(* ServerInfo                                                    *)
(* ══════════════════════════════════════════════════════════════ *)

let test_server_info_roundtrip () =
  let s = { Server_info.name = "test"; version = "0.1.0" } in
  let s' = Server_info.t_of_yojson (Server_info.yojson_of_t s) in
  Alcotest.(check string) "name" "test" s'.name;
  Alcotest.(check string) "version" "0.1.0" s'.version

let test_server_info_idempotent () =
  let s = { Server_info.name = "x"; version = "1.0" } in
  let j1 = Server_info.yojson_of_t s |> Yojson.Safe.to_string in
  let j2 = Server_info.yojson_of_t s |> Yojson.Safe.to_string in
  Alcotest.(check string) "same" j1 j2

(* ══════════════════════════════════════════════════════════════ *)
(* Codec: decode client → server                                 *)
(* ══════════════════════════════════════════════════════════════ *)

let test_decode_initialize () =
  let json = Yojson.Safe.from_string
    {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"t","version":"1"}}}|} in
  match Codec.decode json with
  | Ok (Codec.Request (Id.Int 1, Codec.Initialize _)) -> ()
  | _ -> Alcotest.fail "Initialize"

let test_decode_ping () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":1,"method":"ping"}|} in
  match Codec.decode json with Ok (Codec.Request (_, Codec.Ping)) -> () | _ -> Alcotest.fail "Ping"

let test_decode_tools_list () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":2,"method":"tools/list"}|} in
  match Codec.decode json with Ok (Codec.Request (_, Codec.Tools_list _)) -> () | _ -> Alcotest.fail "Tools_list"

let test_decode_tools_list_cursor () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":3,"method":"tools/list","params":{"cursor":"abc"}}|} in
  match Codec.decode json with
  | Ok (Codec.Request (_, Codec.Tools_list (Some { cursor = Some "abc" }))) -> ()
  | _ -> Alcotest.fail "Tools_list cursor"

let test_decode_tools_call () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":4,"method":"tools/call","params":{"name":"echo","arguments":{"text":"hi"}}}|} in
  match Codec.decode json with
  | Ok (Codec.Request (_, Codec.Tools_call { name = "echo"; _ })) -> ()
  | _ -> Alcotest.fail "Tools_call"

let test_decode_tools_call_no_args () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":5,"method":"tools/call","params":{"name":"ping"}}|} in
  match Codec.decode json with
  | Ok (Codec.Request (_, Codec.Tools_call { name = "ping"; arguments = None; _ })) -> ()
  | _ -> Alcotest.fail "Tools_call no args"

let test_decode_tools_call_meta () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":6,"method":"tools/call","params":{"name":"slow","_meta":{"progressToken":99}}}|} in
  match Codec.decode json with
  | Ok (Codec.Request (_, Codec.Tools_call { _meta = Some _; _ })) -> ()
  | _ -> Alcotest.fail "Tools_call _meta"

let test_decode_resources_list () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":7,"method":"resources/list"}|} in
  match Codec.decode json with Ok (Codec.Request (_, Codec.Resources_list _)) -> () | _ -> Alcotest.fail "Resources_list"

let test_decode_resources_read () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":8,"method":"resources/read","params":{"uri":"file:///a"}}|} in
  match Codec.decode json with
  | Ok (Codec.Request (_, Codec.Resources_read { uri = "file:///a" })) -> ()
  | _ -> Alcotest.fail "Resources_read"

let test_decode_templates_list () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":9,"method":"resources/templates/list"}|} in
  match Codec.decode json with
  | Ok (Codec.Request (_, Codec.Resources_templates_list _)) -> ()
  | _ -> Alcotest.fail "Resources_templates_list"

let test_decode_subscribe () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":10,"method":"resources/subscribe","params":{"uri":"file:///a"}}|} in
  match Codec.decode json with
  | Ok (Codec.Request (_, Codec.Resources_subscribe { uri = "file:///a" })) -> ()
  | _ -> Alcotest.fail "Resources_subscribe"

let test_decode_unsubscribe () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":11,"method":"resources/unsubscribe","params":{"uri":"file:///a"}}|} in
  match Codec.decode json with
  | Ok (Codec.Request (_, Codec.Resources_unsubscribe { uri = "file:///a" })) -> ()
  | _ -> Alcotest.fail "Resources_unsubscribe"

let test_decode_prompts_list () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":12,"method":"prompts/list"}|} in
  match Codec.decode json with Ok (Codec.Request (_, Codec.Prompts_list _)) -> () | _ -> Alcotest.fail "Prompts_list"

let test_decode_prompts_get () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":13,"method":"prompts/get","params":{"name":"review"}}|} in
  match Codec.decode json with
  | Ok (Codec.Request (_, Codec.Prompts_get { name = "review"; _ })) -> ()
  | _ -> Alcotest.fail "Prompts_get"

let test_decode_completion () =
  let json = Yojson.Safe.from_string
    {|{"jsonrpc":"2.0","id":14,"method":"completion/complete","params":{"ref":{"type":"ref/prompt","name":"r"},"argument":{"name":"l","value":"p"}}}|} in
  match Codec.decode json with
  | Ok (Codec.Request (_, Codec.Completion_complete _)) -> ()
  | _ -> Alcotest.fail "Completion_complete"

let test_decode_logging_set_level () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":15,"method":"logging/setLevel","params":{"level":"error"}}|} in
  match Codec.decode json with
  | Ok (Codec.Request (_, Codec.Logging_set_level { level = "error" })) -> ()
  | _ -> Alcotest.fail "Logging_set_level"

let test_decode_initialized () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","method":"notifications/initialized"}|} in
  match Codec.decode json with Ok (Codec.Notification Codec.Initialized) -> () | _ -> Alcotest.fail "Initialized"

let test_decode_cancelled () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":42,"reason":"timeout"}}|} in
  match Codec.decode json with
  | Ok (Codec.Notification (Codec.Cancelled { request_id = Id.Int 42; reason = Some "timeout" })) -> ()
  | _ -> Alcotest.fail "Cancelled"

let test_decode_cancelled_no_reason () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":1}}|} in
  match Codec.decode json with
  | Ok (Codec.Notification (Codec.Cancelled { reason = None; _ })) -> ()
  | _ -> Alcotest.fail "Cancelled no reason"

let test_decode_cancelled_string_id () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":"abc"}}|} in
  match Codec.decode json with
  | Ok (Codec.Notification (Codec.Cancelled { request_id = Id.String "abc"; _ })) -> ()
  | _ -> Alcotest.fail "Cancelled string id"

let test_decode_cancelled_no_params () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","method":"notifications/cancelled"}|} in
  match Codec.decode json with
  | Ok (Codec.Notification _) -> () | Error _ -> Alcotest.fail "malformed cancelled should be notification"
  | _ -> Alcotest.fail "notification"

let test_decode_cancelled_malformed () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":true}}|} in
  match Codec.decode json with
  | Ok (Codec.Notification _) -> () | Error _ -> Alcotest.fail "malformed cancelled should degrade"
  | _ -> Alcotest.fail "notification"

let test_decode_roots_list_changed () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","method":"notifications/roots/list_changed"}|} in
  match Codec.decode json with
  | Ok (Codec.Notification Codec.Roots_list_changed) -> ()
  | _ -> Alcotest.fail "Roots_list_changed"

let test_decode_unknown_method () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":99,"method":"future/method"}|} in
  match Codec.decode json with
  | Ok (Codec.Request (_, Codec.Unknown "future/method")) -> ()
  | _ -> Alcotest.fail "Unknown"

let test_decode_unknown_notification () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","method":"notifications/future"}|} in
  match Codec.decode json with
  | Ok (Codec.Notification (Codec.Unknown_notification "notifications/future")) -> ()
  | _ -> Alcotest.fail "Unknown_notification"

(* Negative *)
let test_decode_invalid_jsonrpc () =
  let json = Yojson.Safe.from_string {|{"id":1,"method":"ping"}|} in
  match Codec.decode json with Error _ -> () | Ok _ -> Alcotest.fail "reject"

let test_decode_not_object () =
  match Codec.decode (`String "nope") with Error _ -> () | Ok _ -> Alcotest.fail "reject"

let test_decode_no_method () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":1}|} in
  match Codec.decode json with Error _ -> () | Ok _ -> Alcotest.fail "reject"

(* Boundary: string id *)
let test_decode_string_id () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":"abc","method":"ping"}|} in
  match Codec.decode json with
  | Ok (Codec.Request (Id.String "abc", Codec.Ping)) -> ()
  | _ -> Alcotest.fail "string id"

(* Invariant: notification has no id *)
let test_decode_notification_no_id () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","method":"notifications/initialized"}|} in
  match Codec.decode json with
  | Ok (Codec.Notification _) -> () | Ok (Codec.Request _) -> Alcotest.fail "no request" | _ -> Alcotest.fail "ok"

(* Invariant: request has id *)
let test_decode_request_has_id () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":7,"method":"ping"}|} in
  match Codec.decode json with
  | Ok (Codec.Request (Id.Int 7, _)) -> () | _ -> Alcotest.fail "id"

(* ── Codec: decode Response (client → server) ──────────────── *)

(* Happy: response with result *)
let test_decode_response_result () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":1,"result":{"role":"assistant"}}|} in
  match Codec.decode json with
  | Ok (Codec.Response (Id.Int 1, resp)) ->
    (match resp with `Assoc f -> Alcotest.(check bool) "has role" true (List.mem_assoc "role" f) | _ -> Alcotest.fail "obj")
  | _ -> Alcotest.fail "expected Response"

(* Happy: response with error *)
let test_decode_response_error () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":2,"error":{"code":-1,"message":"rejected"}}|} in
  match Codec.decode json with
  | Ok (Codec.Response (Id.Int 2, _)) -> ()
  | _ -> Alcotest.fail "expected Response"

(* Equivalence: response with string id *)
let test_decode_response_string_id () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":"abc","result":{}}|} in
  match Codec.decode json with
  | Ok (Codec.Response (Id.String "abc", _)) -> ()
  | _ -> Alcotest.fail "expected Response with string id"

(* Invariant: response has no method field *)
let test_decode_response_no_method () =
  let json = Yojson.Safe.from_string {|{"jsonrpc":"2.0","id":1,"result":{}}|} in
  match Codec.decode json with
  | Ok (Codec.Response _) -> ()
  | Ok (Codec.Request _) -> Alcotest.fail "should not be Request"
  | _ -> Alcotest.fail "expected Response"

(* ══════════════════════════════════════════════════════════════ *)
(* Codec: encode server → client                                 *)
(* ══════════════════════════════════════════════════════════════ *)

let test_encode_result () =
  match Codec.encode_result (Id.Int 1) (`Assoc []) with
  | `Assoc f ->
    Alcotest.(check bool) "jsonrpc" true (List.mem_assoc "jsonrpc" f);
    Alcotest.(check bool) "id" true (List.mem_assoc "id" f);
    Alcotest.(check bool) "result" true (List.mem_assoc "result" f)
  | _ -> Alcotest.fail "object"

let test_encode_error () =
  match Codec.encode_error Id.Null (Error.parse_error "bad") with
  | `Assoc f ->
    Alcotest.(check bool) "error" true (List.mem_assoc "error" f);
    (match List.assoc_opt "id" f with Some `Null -> () | _ -> Alcotest.fail "null id")
  | _ -> Alcotest.fail "object"

let test_encode_result_string_id () =
  match Codec.encode_result (Id.String "x-1") `Null with
  | `Assoc f -> (match List.assoc_opt "id" f with Some (`String "x-1") -> () | _ -> Alcotest.fail "string id")
  | _ -> Alcotest.fail "object"

let test_encode_error_int_id () =
  match Codec.encode_error (Id.Int 7) (Error.internal_error "x") with
  | `Assoc f -> (match List.assoc_opt "id" f with Some (`Int 7) -> () | _ -> Alcotest.fail "int id")
  | _ -> Alcotest.fail "object"

let test_encode_request () =
  match Codec.encode_request (Id.Int 1) "sampling/createMessage" (`Assoc [("maxTokens", `Int 100)]) with
  | `Assoc f ->
    (match List.assoc_opt "method" f with Some (`String "sampling/createMessage") -> () | _ -> Alcotest.fail "method");
    Alcotest.(check bool) "params" true (List.mem_assoc "params" f)
  | _ -> Alcotest.fail "object"

let test_encode_notification_with_params () =
  match Codec.encode_notification "notifications/resources/updated" (Some (`Assoc [("uri", `String "file:///a")])) with
  | `Assoc f ->
    (match List.assoc_opt "method" f with Some (`String "notifications/resources/updated") -> () | _ -> Alcotest.fail "method");
    Alcotest.(check bool) "params" true (List.mem_assoc "params" f)
  | _ -> Alcotest.fail "object"

let test_encode_notification_no_params () =
  match Codec.encode_notification "notifications/resources/list_changed" None with
  | `Assoc f ->
    Alcotest.(check bool) "no params" false (List.mem_assoc "params" f)
  | _ -> Alcotest.fail "object"

let test_encode_has_jsonrpc () =
  match Codec.encode_result (Id.Int 1) `Null with
  | `Assoc f -> (match List.assoc_opt "jsonrpc" f with Some (`String "2.0") -> () | _ -> Alcotest.fail "2.0")
  | _ -> Alcotest.fail "object"

let test_encode_idempotent () =
  let j1 = Codec.encode_result (Id.Int 1) (`Assoc [("tools", `List [])]) |> Yojson.Safe.to_string in
  let j2 = Codec.encode_result (Id.Int 1) (`Assoc [("tools", `List [])]) |> Yojson.Safe.to_string in
  Alcotest.(check string) "same" j1 j2

(* ══════════════════════════════════════════════════════════════ *)
(* Boundary, negative, and idempotency tests                     *)
(* ══════════════════════════════════════════════════════════════ *)

(* Annotations: negative — invalid json *)
let test_annotations_invalid () =
  match Annotations.t_of_yojson (`String "nope") with exception _ -> () | _ -> Alcotest.fail "reject"

(* Tool: negative — invalid json *)
let test_tool_invalid () =
  match Tool.t_of_yojson (`String "x") with exception _ -> () | _ -> Alcotest.fail "reject"

(* Tool: boundary — empty name *)
let test_tool_empty_name () =
  let t = { Tool.name = ""; description = None; input_schema = `Assoc []; annotations = None } in
  let t' = Tool.t_of_yojson (Tool.yojson_of_t t) in
  Alcotest.(check string) "empty" "" t'.name

(* Tool: idempotent *)
let test_tool_idempotent () =
  let t = { Tool.name = "x"; description = None; input_schema = `Assoc []; annotations = None } in
  let j1 = Tool.yojson_of_t t |> Yojson.Safe.to_string in
  let j2 = Tool.yojson_of_t t |> Yojson.Safe.to_string in
  Alcotest.(check string) "same" j1 j2

(* CallToolResult: idempotent *)
let test_result_idempotent () =
  let r = { Call_tool_result.content = [Content.text "x"]; is_error = false; meta = None } in
  let j1 = Call_tool_result.yojson_of_t r |> Yojson.Safe.to_string in
  let j2 = Call_tool_result.yojson_of_t r |> Yojson.Safe.to_string in
  Alcotest.(check string) "same" j1 j2

(* Resource: boundary — empty uri *)
let test_resource_empty_uri () =
  let r = { Resource.uri = ""; name = ""; description = None; mime_type = None } in
  let r' = Resource.t_of_yojson (Resource.yojson_of_t r) in
  Alcotest.(check string) "empty uri" "" r'.uri

(* Prompt: boundary — empty name *)
let test_prompt_empty_name () =
  let p = { Prompt.name = ""; description = None; arguments = None } in
  let p' = Prompt.t_of_yojson (Prompt.yojson_of_t p) in
  Alcotest.(check string) "empty" "" p'.name

(* Progress: boundary — int vs string token *)
let test_progress_int_token () =
  let p = { Progress.token = Id.Int 99; progress = 0.5; total = None; message = None } in
  match Progress.yojson_of_notification p with
  | `Assoc f -> (match List.assoc_opt "params" f with
    | Some (`Assoc pf) -> (match List.assoc_opt "progressToken" pf with Some (`Int 99) -> () | _ -> Alcotest.fail "int token")
    | _ -> Alcotest.fail "params")
  | _ -> Alcotest.fail "object"

let test_progress_string_token () =
  let p = { Progress.token = Id.String "tok"; progress = 0.5; total = None; message = None } in
  match Progress.yojson_of_notification p with
  | `Assoc f -> (match List.assoc_opt "params" f with
    | Some (`Assoc pf) -> (match List.assoc_opt "progressToken" pf with Some (`String "tok") -> () | _ -> Alcotest.fail "string token")
    | _ -> Alcotest.fail "params")
  | _ -> Alcotest.fail "object"

(* Logging: boundary — empty data *)
let test_logging_empty_data () =
  let l = { Logging.level = Logging_level.Debug; logger = None; data = `Null } in
  match Logging.yojson_of_notification l with
  | `Assoc f -> (match List.assoc_opt "params" f with
    | Some (`Assoc pf) -> (match List.assoc_opt "data" pf with Some `Null -> () | _ -> Alcotest.fail "data")
    | _ -> Alcotest.fail "params")
  | _ -> Alcotest.fail "object"

(* Logging: idempotent *)
let test_logging_idempotent () =
  let l = { Logging.level = Logging_level.Info; logger = Some "x"; data = `String "y" } in
  let j1 = Logging.yojson_of_notification l |> Yojson.Safe.to_string in
  let j2 = Logging.yojson_of_notification l |> Yojson.Safe.to_string in
  Alcotest.(check string) "same" j1 j2

(* Completion: boundary — empty values *)
let test_completion_empty_values () =
  let r = { Completion_result.values = []; total = None; has_more = None } in
  match Completion_result.yojson_of_t r with
  | `Assoc f -> (match List.assoc_opt "completion" f with
    | Some (`Assoc cf) -> (match List.assoc_opt "values" cf with Some (`List []) -> () | _ -> Alcotest.fail "empty")
    | _ -> Alcotest.fail "completion")
  | _ -> Alcotest.fail "object"

(* Completion: idempotent *)
let test_completion_idempotent () =
  let r = { Completion_result.values = ["a"; "b"]; total = Some 5; has_more = Some false } in
  let j1 = Completion_result.yojson_of_t r |> Yojson.Safe.to_string in
  let j2 = Completion_result.yojson_of_t r |> Yojson.Safe.to_string in
  Alcotest.(check string) "same" j1 j2

(* Capabilities: idempotent *)
let test_caps_idempotent () =
  let c = { Capabilities.tools = Some { list_changed = Some true };
            resources = None; prompts = None; logging = None; completions = None } in
  let j1 = Capabilities.yojson_of_t c |> Yojson.Safe.to_string in
  let j2 = Capabilities.yojson_of_t c |> Yojson.Safe.to_string in
  Alcotest.(check string) "same" j1 j2

(* ServerInfo: boundary — empty name *)
let test_server_info_empty () =
  let s = { Server_info.name = ""; version = "" } in
  let s' = Server_info.t_of_yojson (Server_info.yojson_of_t s) in
  Alcotest.(check string) "empty name" "" s'.name;
  Alcotest.(check string) "empty version" "" s'.version

(* ══════════════════════════════════════════════════════════════ *)
(* Runner                                                        *)
(* ══════════════════════════════════════════════════════════════ *)

let () =
  Alcotest.run "mcp-protocol" [
    "id", [
      Alcotest.test_case "int roundtrip" `Quick test_id_int_roundtrip;
      Alcotest.test_case "string roundtrip" `Quick test_id_string_roundtrip;
      Alcotest.test_case "null encode" `Quick test_id_null_encode;
      Alcotest.test_case "invalid bool" `Quick test_id_invalid_bool;
      Alcotest.test_case "invalid float" `Quick test_id_invalid_float;
      Alcotest.test_case "invalid array" `Quick test_id_invalid_array;
      Alcotest.test_case "zero" `Quick test_id_zero;
      Alcotest.test_case "negative" `Quick test_id_negative;
      Alcotest.test_case "empty string" `Quick test_id_empty_string;
      Alcotest.test_case "int json" `Quick test_id_int_json;
      Alcotest.test_case "string json" `Quick test_id_string_json;
      Alcotest.test_case "idempotent" `Quick test_id_idempotent;
    ];
    "error", [
      Alcotest.test_case "roundtrip" `Quick test_error_roundtrip;
      Alcotest.test_case "with data" `Quick test_error_with_data;
      Alcotest.test_case "invalid json" `Quick test_error_invalid_json;
      Alcotest.test_case "empty message" `Quick test_error_empty_message;
      Alcotest.test_case "constructors" `Quick test_error_constructors;
      Alcotest.test_case "no data omitted" `Quick test_error_no_data_omitted;
      Alcotest.test_case "json format" `Quick test_error_json_format;
      Alcotest.test_case "idempotent" `Quick test_error_idempotent;
    ];
    "annotations", [
      Alcotest.test_case "roundtrip" `Quick test_annotations_roundtrip;
      Alcotest.test_case "audience only" `Quick test_annotations_audience_only;
      Alcotest.test_case "priority only" `Quick test_annotations_priority_only;
      Alcotest.test_case "from empty" `Quick test_annotations_from_empty;
      Alcotest.test_case "priority zero" `Quick test_annotations_priority_zero;
      Alcotest.test_case "priority one" `Quick test_annotations_priority_one;
      Alcotest.test_case "empty audience" `Quick test_annotations_empty_audience;
      Alcotest.test_case "invalid" `Quick test_annotations_invalid;
      Alcotest.test_case "idempotent" `Quick test_annotations_idempotent;
    ];
    "content", [
      Alcotest.test_case "text roundtrip" `Quick test_content_text_roundtrip;
      Alcotest.test_case "image roundtrip" `Quick test_content_image_roundtrip;
      Alcotest.test_case "audio roundtrip" `Quick test_content_audio_roundtrip;
      Alcotest.test_case "resource" `Quick test_content_resource;
      Alcotest.test_case "text with annotations" `Quick test_content_text_with_annotations;
      Alcotest.test_case "image with annotations" `Quick test_content_image_with_annotations;
      Alcotest.test_case "no annotations" `Quick test_content_no_annotations;
      Alcotest.test_case "unknown type" `Quick test_content_unknown_type;
      Alcotest.test_case "empty text" `Quick test_content_empty_text;
      Alcotest.test_case "has type field" `Quick test_content_has_type;
      Alcotest.test_case "annotations omitted" `Quick test_content_annotations_omitted;
      Alcotest.test_case "annotations roundtrip" `Quick test_content_annotations_roundtrip;
      Alcotest.test_case "idempotent" `Quick test_content_idempotent;
    ];
    "tool", [
      Alcotest.test_case "roundtrip" `Quick test_tool_roundtrip;
      Alcotest.test_case "no description" `Quick test_tool_no_description;
      Alcotest.test_case "camelCase" `Quick test_tool_camelcase;
      Alcotest.test_case "with annotations" `Quick test_tool_with_annotations;
      Alcotest.test_case "invalid" `Quick test_tool_invalid;
      Alcotest.test_case "empty name" `Quick test_tool_empty_name;
      Alcotest.test_case "idempotent" `Quick test_tool_idempotent;
    ];
    "call_tool_result", [
      Alcotest.test_case "success" `Quick test_result_success;
      Alcotest.test_case "error" `Quick test_result_error;
      Alcotest.test_case "no isError = false" `Quick test_result_no_is_error_means_false;
      Alcotest.test_case "error preserves content" `Quick test_result_error_preserves_content;
      Alcotest.test_case "empty content" `Quick test_result_empty_content;
      Alcotest.test_case "with meta" `Quick test_result_with_meta;
      Alcotest.test_case "no meta compat" `Quick test_result_no_meta_compat;
      Alcotest.test_case "meta omitted" `Quick test_result_meta_omitted;
      Alcotest.test_case "meta roundtrip" `Quick test_result_meta_roundtrip;
      Alcotest.test_case "idempotent" `Quick test_result_idempotent;
    ];
    "resource", [
      Alcotest.test_case "roundtrip" `Quick test_resource_roundtrip;
      Alcotest.test_case "minimal" `Quick test_resource_minimal;
      Alcotest.test_case "camelCase" `Quick test_resource_camelcase;
      Alcotest.test_case "invalid" `Quick test_resource_invalid;
      Alcotest.test_case "empty uri" `Quick test_resource_empty_uri;
      Alcotest.test_case "idempotent" `Quick test_resource_idempotent;
      Alcotest.test_case "contents text" `Quick test_rc_text;
      Alcotest.test_case "contents blob" `Quick test_rc_blob;
      Alcotest.test_case "template roundtrip" `Quick test_rt_roundtrip;
      Alcotest.test_case "template minimal" `Quick test_rt_minimal;
      Alcotest.test_case "template camelCase" `Quick test_rt_camelcase;
    ];
    "prompt", [
      Alcotest.test_case "roundtrip" `Quick test_prompt_roundtrip;
      Alcotest.test_case "minimal" `Quick test_prompt_minimal;
      Alcotest.test_case "empty name" `Quick test_prompt_empty_name;
      Alcotest.test_case "invalid" `Quick test_prompt_invalid;
      Alcotest.test_case "idempotent" `Quick test_prompt_idempotent;
      Alcotest.test_case "message roundtrip" `Quick test_prompt_message_roundtrip;
      Alcotest.test_case "message user" `Quick test_prompt_message_user;
      Alcotest.test_case "message assistant" `Quick test_prompt_message_assistant;
      Alcotest.test_case "argument required" `Quick test_prompt_argument_required;
      Alcotest.test_case "get result meta" `Quick test_prompt_get_result_with_meta;
    ];
    "progress", [
      Alcotest.test_case "full" `Quick test_progress_full;
      Alcotest.test_case "minimal" `Quick test_progress_minimal;
      Alcotest.test_case "has jsonrpc" `Quick test_progress_has_jsonrpc;
      Alcotest.test_case "int token" `Quick test_progress_int_token;
      Alcotest.test_case "string token" `Quick test_progress_string_token;
      Alcotest.test_case "idempotent" `Quick test_progress_idempotent;
    ];
    "logging", [
      Alcotest.test_case "all levels" `Quick test_logging_all_levels;
      Alcotest.test_case "invalid level" `Quick test_logging_invalid_level;
      Alcotest.test_case "level order" `Quick test_logging_level_order;
      Alcotest.test_case "encode" `Quick test_logging_encode;
      Alcotest.test_case "no logger" `Quick test_logging_no_logger;
      Alcotest.test_case "empty data" `Quick test_logging_empty_data;
      Alcotest.test_case "idempotent" `Quick test_logging_idempotent;
    ];
    "completion", [
      Alcotest.test_case "ref prompt" `Quick test_completion_ref_prompt;
      Alcotest.test_case "ref resource" `Quick test_completion_ref_resource;
      Alcotest.test_case "ref unknown" `Quick test_completion_ref_unknown;
      Alcotest.test_case "result encode" `Quick test_completion_result_encode;
      Alcotest.test_case "result minimal" `Quick test_completion_result_minimal;
      Alcotest.test_case "empty values" `Quick test_completion_empty_values;
      Alcotest.test_case "idempotent" `Quick test_completion_idempotent;
    ];
    "capabilities", [
      Alcotest.test_case "full" `Quick test_caps_full;
      Alcotest.test_case "tools only" `Quick test_caps_tools_only;
      Alcotest.test_case "camelCase" `Quick test_caps_camelcase;
      Alcotest.test_case "idempotent" `Quick test_caps_idempotent;
    ];
    "server_info", [
      Alcotest.test_case "roundtrip" `Quick test_server_info_roundtrip;
      Alcotest.test_case "idempotent" `Quick test_server_info_idempotent;
      Alcotest.test_case "empty" `Quick test_server_info_empty;
    ];
    "codec_decode", [
      Alcotest.test_case "initialize" `Quick test_decode_initialize;
      Alcotest.test_case "ping" `Quick test_decode_ping;
      Alcotest.test_case "tools/list" `Quick test_decode_tools_list;
      Alcotest.test_case "tools/list cursor" `Quick test_decode_tools_list_cursor;
      Alcotest.test_case "tools/call" `Quick test_decode_tools_call;
      Alcotest.test_case "tools/call no args" `Quick test_decode_tools_call_no_args;
      Alcotest.test_case "tools/call _meta" `Quick test_decode_tools_call_meta;
      Alcotest.test_case "resources/list" `Quick test_decode_resources_list;
      Alcotest.test_case "resources/read" `Quick test_decode_resources_read;
      Alcotest.test_case "templates/list" `Quick test_decode_templates_list;
      Alcotest.test_case "subscribe" `Quick test_decode_subscribe;
      Alcotest.test_case "unsubscribe" `Quick test_decode_unsubscribe;
      Alcotest.test_case "prompts/list" `Quick test_decode_prompts_list;
      Alcotest.test_case "prompts/get" `Quick test_decode_prompts_get;
      Alcotest.test_case "completion" `Quick test_decode_completion;
      Alcotest.test_case "logging/setLevel" `Quick test_decode_logging_set_level;
      Alcotest.test_case "initialized" `Quick test_decode_initialized;
      Alcotest.test_case "cancelled" `Quick test_decode_cancelled;
      Alcotest.test_case "cancelled no reason" `Quick test_decode_cancelled_no_reason;
      Alcotest.test_case "cancelled string id" `Quick test_decode_cancelled_string_id;
      Alcotest.test_case "cancelled no params" `Quick test_decode_cancelled_no_params;
      Alcotest.test_case "cancelled malformed" `Quick test_decode_cancelled_malformed;
      Alcotest.test_case "roots/list_changed" `Quick test_decode_roots_list_changed;
      Alcotest.test_case "unknown method" `Quick test_decode_unknown_method;
      Alcotest.test_case "unknown notification" `Quick test_decode_unknown_notification;
      Alcotest.test_case "invalid jsonrpc" `Quick test_decode_invalid_jsonrpc;
      Alcotest.test_case "not object" `Quick test_decode_not_object;
      Alcotest.test_case "no method" `Quick test_decode_no_method;
      Alcotest.test_case "string id" `Quick test_decode_string_id;
      Alcotest.test_case "notification no id" `Quick test_decode_notification_no_id;
      Alcotest.test_case "request has id" `Quick test_decode_request_has_id;
    ];
    "codec_response", [
      Alcotest.test_case "result" `Quick test_decode_response_result;
      Alcotest.test_case "error" `Quick test_decode_response_error;
      Alcotest.test_case "string id" `Quick test_decode_response_string_id;
      Alcotest.test_case "no method" `Quick test_decode_response_no_method;
    ];
    "codec_encode", [
      Alcotest.test_case "result" `Quick test_encode_result;
      Alcotest.test_case "error" `Quick test_encode_error;
      Alcotest.test_case "result string id" `Quick test_encode_result_string_id;
      Alcotest.test_case "error int id" `Quick test_encode_error_int_id;
      Alcotest.test_case "request" `Quick test_encode_request;
      Alcotest.test_case "notification params" `Quick test_encode_notification_with_params;
      Alcotest.test_case "notification no params" `Quick test_encode_notification_no_params;
      Alcotest.test_case "has jsonrpc" `Quick test_encode_has_jsonrpc;
      Alcotest.test_case "idempotent" `Quick test_encode_idempotent;
    ];
  ]
