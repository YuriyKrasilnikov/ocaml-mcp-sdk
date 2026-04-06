(** Origin header validation for DNS rebinding protection.

    Validates the Origin header on incoming HTTP requests against
    a list of allowed origins. When the allowed list is empty,
    all origins are permitted. Missing Origin headers are allowed
    per the MCP specification. *)

let check ~allowed_origins headers =
  if allowed_origins = [] then true
  else match Cohttp.Header.get headers "origin" with
    | None -> true
    | Some origin -> List.mem origin allowed_origins
