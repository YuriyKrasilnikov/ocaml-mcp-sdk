open Mcp_protocol

type t = {
  info : Tool.t;
  handler : Handler.tool_handler;
  compiled_schema : Jsonschema_validation.validator;
}

let make ~name ?description ~schema ~handler ?annotations () =
  let info = { Tool.name; description; input_schema = schema; annotations } in
  let compiled_schema = Jsonschema_validation.compile schema in
  { info; handler; compiled_schema }
