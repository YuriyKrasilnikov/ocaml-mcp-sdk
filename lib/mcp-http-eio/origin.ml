(** Origin header validation for HTTP transport.

    Checks Origin header against allowed origins list.
    Empty allowed list or missing Origin → reject. *)

let check (headers : Http.Header.t) (allowed_origins : string list) : (unit, string) result =
  if allowed_origins = [] then
    Error "no origins allowed"
  else
    match Http.Header.get headers "origin" with
    | None -> Error "missing Origin header"
    | Some origin ->
      if List.mem origin allowed_origins then Ok ()
      else Error (Printf.sprintf "origin %s not allowed" origin)
