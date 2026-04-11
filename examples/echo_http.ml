(** Echo server over Streamable HTTP transport.

    Exposes a single "echo" tool via HTTP with SSE streaming.
    Run with: dune exec examples/echo_http.exe
    Then connect via POST http://localhost:8080/mcp *)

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
    ~name:"echo-http-server" ~version:"0.1.0"
    ~tools:[echo_tool] ()
  in
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let net = Eio.Stdenv.net env in
  let cohttp_server = Mcp_http_eio.Http_server.make
    ~server ~clock
    ~allowed_origins:["http://localhost:8080"]
  in
  let socket = Eio.Net.listen net ~sw:(Eio.Switch.run_protected Fun.id)
    ~backlog:128 ~reuse_addr:true
    (`Tcp (Eio.Net.Ipaddr.V4.loopback, 8080))
  in
  Eio.traceln "Echo HTTP server listening on http://localhost:8080/mcp";
  Cohttp_eio.Server.run socket cohttp_server
    ~on_error:(fun exn -> Eio.traceln "Error: %s" (Printexc.to_string exn))
