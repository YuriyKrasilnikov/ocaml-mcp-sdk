(** Generic transport interface for MCP communication.

    Defines the tri-state receive result and send result types,
    and the module type [S] that all transports implement. *)

(** Result of receiving a message from the transport. *)
type recv_result =
  | Message of Yojson.Safe.t
  | Parse_error of string
  | Closed

(** Result of sending a message. *)
type send_result = (unit, string) result

(** Transport module type. *)
module type S = sig
  type t
  val recv : t -> recv_result
  val send : t -> Yojson.Safe.t -> send_result
  val close : t -> unit
end
