(** Minimal MCP server example.

    Provides one tool ["echo"] that returns its input text.
    Communicates over stdio using NDJSON framing. *)

let echo_schema =
  Yojson.Safe.from_string
    {|{"type":"object","properties":{"text":{"type":"string","description":"Text to echo back"}},"required":["text"]}|}

let echo_tool =
  Mcp_sdk.Tool_def.make ~name:"echo"
    ~description:"Returns the input text unchanged" ~schema:echo_schema
    ~handler:(fun _notify _peer args ->
      match args with
      | Some (`Assoc fields) -> (
          match List.assoc_opt "text" fields with
          | Some (`String s) -> Ok [ Mcp_protocol.Content.text s ]
          | _ -> Error "missing or invalid 'text' argument")
      | _ -> Error "expected object arguments")
    ()

let () =
  let server =
    Mcp_sdk.Server.create ~name:"echo-server" ~version:"0.1.0"
      ~tools:[ echo_tool ] ()
  in
  let transport = Mcp_transport.Stdio.create ~ic:stdin ~oc:stdout in
  let read () = Mcp_transport.Stdio.recv transport in
  let write json = Mcp_transport.Stdio.send transport json in
  Mcp_sdk.Run.run ~server ~read ~write ()
