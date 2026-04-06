(** Tool definition combining metadata with handler.

    Pairs the protocol-level tool description with the handler function
    that implements the tool's behavior. *)

open Mcp_protocol

type t = {
  info : Tool.t;
  handler : Handler.tool_handler;
}

let make ~name ?description ~schema ~handler () =
  let info = { Tool.name; description; input_schema = schema; annotations = None } in
  { info; handler }
