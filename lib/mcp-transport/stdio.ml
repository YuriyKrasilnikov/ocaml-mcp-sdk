(** Stdio transport with NDJSON framing.

    Reads JSON-RPC messages from an input channel and writes to an
    output channel. Each message is one line of JSON terminated by
    newline. Distinguishes EOF (Closed) from invalid JSON (Parse_error). *)

type t = {
  ic : in_channel;
  mutable oc : out_channel option;
}

let create ~ic ~oc = { ic; oc = Some oc }

let recv t =
  try
    let line = input_line t.ic in
    match Ndjson.decode line with
    | Some json -> Transport.Message json
    | None -> Transport.Parse_error line
  with End_of_file -> Transport.Closed

let send t json =
  match t.oc with
  | None -> Error "transport closed"
  | Some oc ->
    try
      output_string oc (Ndjson.encode json);
      flush oc;
      Ok ()
    with Sys_error e -> Error e

let close t =
  (match t.oc with
   | Some oc -> (try close_out_noerr oc with _ -> ())
   | None -> ());
  t.oc <- None
