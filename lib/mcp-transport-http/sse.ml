(** Server-Sent Events (SSE) formatting.

    Formats data into SSE wire format per the WHATWG specification.
    Multiline data is split into multiple [data:] lines. *)

let format ?id ?event data =
  let buf = Buffer.create (String.length data + 32) in
  (match id with
   | Some id -> Buffer.add_string buf (Printf.sprintf "id: %s\n" id)
   | None -> ());
  (match event with
   | Some ev -> Buffer.add_string buf (Printf.sprintf "event: %s\n" ev)
   | None -> ());
  let lines = String.split_on_char '\n' data in
  List.iter (fun line ->
    Buffer.add_string buf (Printf.sprintf "data: %s\n" line)
  ) lines;
  Buffer.add_char buf '\n';
  Buffer.contents buf
