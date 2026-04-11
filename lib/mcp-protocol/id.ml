(** JSON-RPC request identifier.

    String or integer. Null is not allowed for requests per MCP spec:
    "Unlike base JSON-RPC, the ID MUST NOT be null." (M-BP-04)

    For error responses where the request ID could not be determined,
    use [encode_null_id] which produces JSON null without exposing
    it in the type system. *)

type t =
  | Int of int
  | String of string

let yojson_of_t = function
  | Int i -> `Int i
  | String s -> `String s

let t_of_yojson = function
  | `Int i -> Int i
  | `String s -> String s
  | _ -> failwith "id must be int or string"

let encode_null_id () : Yojson.Safe.t = `Null
