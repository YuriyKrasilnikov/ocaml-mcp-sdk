(** MCP session ID management.

    Generates cryptographically secure session IDs using system entropy
    (/dev/urandom). Session IDs contain only visible ASCII characters
    (0x21-0x7E) as required by the MCP specification. *)

let generate () =
  let ic = open_in_bin "/dev/urandom" in
  let bytes = Bytes.create 16 in
  really_input ic bytes 0 16;
  close_in ic;
  let buf = Buffer.create 32 in
  Bytes.iter (fun c ->
    Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c))
  ) bytes;
  Buffer.contents buf

let is_valid id =
  String.length id > 0 &&
  String.to_seq id |> Seq.for_all (fun c ->
    let code = Char.code c in
    code >= 0x21 && code <= 0x7E)
