open Mcp_protocol

let validate_tool_args ~(compiled_schema : Jsonschema_validation.validator)
    (args : Yojson.Safe.t option) : (Yojson.Safe.t option, Error.t) result =
  let check json =
    match Jsonschema_validation.validate compiled_schema json with
    | [] -> Ok ()
    | errs ->
      let msg = String.concat "; " (List.map Jsonschema_core.Error.to_string errs) in
      Error (Error.invalid_params msg) in
  match args with
  | None | Some `Null ->
    (match check (`Assoc []) with Ok () -> Ok None | Error e -> Error e)
  | Some json ->
    (match check json with Ok () -> Ok (Some json) | Error e -> Error e)

let validate_uri (uri : string) : (string, Error.t) result =
  if String.length uri = 0 then
    Error (Error.invalid_params "URI must not be empty")
  else if try ignore (Str.search_forward (Str.regexp_string "..") uri 0); true with Not_found -> false then
    Error (Error.invalid_params "URI must not contain path traversal")
  else Ok uri

let validate_prompt_args ~(declared : Prompt_argument.t list option)
    (provided : Yojson.Safe.t option) : (Yojson.Safe.t option, Error.t) result =
  match declared with
  | None | Some [] -> Ok provided
  | Some args ->
    let required = List.filter (fun (a : Prompt_argument.t) -> a.required = Some true) args in
    if required = [] then Ok provided
    else
      let keys = match provided with Some (`Assoc f) -> List.map fst f | _ -> [] in
      let missing = List.filter (fun (a : Prompt_argument.t) -> not (List.mem a.name keys)) required in
      if missing <> [] then
        Error (Error.invalid_params (Printf.sprintf "missing required: %s"
          (String.concat ", " (List.map (fun (a : Prompt_argument.t) -> a.name) missing))))
      else Ok provided

let validate_completion_ref (ref_json : Yojson.Safe.t) : (Completion_ref.t, Error.t) result =
  try Ok (Completion_ref.t_of_yojson ref_json)
  with Failure msg -> Error (Error.invalid_params msg)

let validate_log_level (s : string) : (Logging_level.t, Error.t) result =
  try Ok (Logging_level.of_string s)
  with Failure msg -> Error (Error.invalid_params msg)
