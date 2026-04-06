(** Newline-delimited JSON (NDJSON) encoding and decoding.

    Each JSON value is serialized as a single line terminated by ['\n'].
    Decoding strips trailing newlines and carriage returns before parsing. *)

let encode (json : Yojson.Safe.t) : string =
  Yojson.Safe.to_string json ^ "\n"

let decode (line : string) : Yojson.Safe.t option =
  let trimmed = String.trim line in
  if String.length trimmed = 0 then None
  else
    try Some (Yojson.Safe.from_string trimmed)
    with _ -> None
