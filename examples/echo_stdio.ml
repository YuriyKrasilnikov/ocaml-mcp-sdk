(** Echo server over stdio transport.

    Exposes a single "echo" tool that returns the input text unchanged.
    Run with: dune exec examples/echo_stdio.exe *)

let () =
  let echo_tool = Mcp_server_eio.Tool_def.make
    ~name:"echo"
    ~description:"Returns the input text unchanged"
    ~schema:(Yojson.Safe.from_string
      {|{"type":"object","properties":{"text":{"type":"string"}},"required":["text"]}|})
    ~handler:(fun _ctx args ->
      match args with
      | Some (`Assoc fields) ->
        (match List.assoc_opt "text" fields with
         | Some (`String s) -> Ok [Mcp_protocol.Content.text s]
         | _ -> Error "missing 'text' argument")
      | _ -> Error "expected object arguments")
    ()
  in
  let server = Mcp_server_eio.Server.create
    ~name:"echo-server" ~version:"0.1.0"
    ~tools:[echo_tool] ()
  in
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock _env in
  let stdin_flow = Eio.Stdenv.stdin _env in
  let stdout_flow = Eio.Stdenv.stdout _env in
  let reader = Eio.Buf_read.of_flow ~max_size:(10 * 1024 * 1024) stdin_flow in
  let recv () : Mcp_server_eio.Transport.recv_result =
    try
      let line = Eio.Buf_read.line reader in
      match Mcp_server_eio.Framing.decode line with
      | Some json -> Message json
      | None -> Parse_error line
    with End_of_file -> Closed
  in
  let send (json : Yojson.Safe.t) : Mcp_server_eio.Transport.send_result =
    Eio.Flow.copy_string (Mcp_server_eio.Framing.encode json) stdout_flow;
    Ok ()
  in
  Mcp_server_eio.Stdio_loop.run ~sw ~server ~clock ~recv ~send ()
