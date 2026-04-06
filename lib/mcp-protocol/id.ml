(** JSON-RPC request identifier.

    Can be an integer, string, or null. Null is used in error responses
    when the request ID cannot be determined. *)

type t =
  | Int of int
  | String of string
  | Null

let yojson_of_t = function
  | Int i -> `Int i
  | String s -> `String s
  | Null -> `Null

let t_of_yojson = function
  | `Int i -> Int i
  | `String s -> String s
  | `Null -> Null
  | _ -> failwith "id must be int, string, or null"
