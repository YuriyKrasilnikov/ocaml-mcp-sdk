(** MCP server configuration.

    Pure module — holds registered handlers and metadata, no IO.
    Query with [info], [capabilities], [tools], [find_tool]. *)

open Mcp_protocol

type t = {
  name : string;
  version : string;
  tools : Tool_def.t list;
  resource_list : Handler.resource_list_handler option;
  resource_read : Handler.resource_read_handler option;
  resource_templates : Handler.resource_templates_handler option;
  resource_subscribe : Handler.resource_subscribe_handler option;
  resource_unsubscribe : Handler.resource_unsubscribe_handler option;
  prompt_list : Handler.prompt_list_handler option;
  prompt_get : Handler.prompt_get_handler option;
  completion : Handler.completion_handler option;
  logging_set_level : Handler.logging_set_level_handler option;
}

let create ~name ~version ~tools
    ?resource_list ?resource_read ?resource_templates
    ?resource_subscribe ?resource_unsubscribe
    ?prompt_list ?prompt_get
    ?completion ?logging_set_level () =
  { name; version; tools;
    resource_list; resource_read; resource_templates;
    resource_subscribe; resource_unsubscribe;
    prompt_list; prompt_get;
    completion; logging_set_level }

let info s = { Server_info.name = s.name; version = s.version }

let capabilities s =
  let tools = Some { Capabilities.Tools.list_changed = Some false } in
  let resources = match s.resource_list with
    | Some _ ->
      let subscribe = match s.resource_subscribe with Some _ -> Some true | None -> None in
      Some { Capabilities.Resources.list_changed = Some false; subscribe }
    | None -> None in
  let prompts = match s.prompt_list with
    | Some _ -> Some { Capabilities.Prompts.list_changed = Some false }
    | None -> None in
  let logging = match s.logging_set_level with
    | Some _ -> Some (`Assoc [])
    | None -> None in
  let completions = match s.completion with
    | Some _ -> Some (`Assoc [])
    | None -> None in
  { Capabilities.tools; resources; prompts; logging; completions }

let tools s = List.map (fun (t : Tool_def.t) -> t.info) s.tools

let find_tool s name =
  List.find_opt (fun (t : Tool_def.t) -> t.info.Tool.name = name) s.tools
