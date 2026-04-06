(** JSON-RPC 2.0 error object.

    Standard error codes from the JSON-RPC specification and
    MCP-specific codes. The optional [data] field carries
    additional error context. *)

open Ppx_yojson_conv_lib.Yojson_conv.Primitives

type json = Yojson.Safe.t

let yojson_of_json (x : json) : Yojson.Safe.t = x
let json_of_yojson (x : Yojson.Safe.t) : json = x

type t = {
  code : int;
  message : string;
  data : json option; [@yojson.option]
} [@@deriving yojson]

let make ~code ~message ?data () = { code; message; data }

let parse_error msg = make ~code:(-32700) ~message:msg ()
let invalid_request msg = make ~code:(-32600) ~message:msg ()
let method_not_found msg = make ~code:(-32601) ~message:msg ()
let invalid_params msg = make ~code:(-32602) ~message:msg ()
let internal_error msg = make ~code:(-32603) ~message:msg ()
