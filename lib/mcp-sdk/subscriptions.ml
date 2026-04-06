(** Resource subscription manager.

    Tracks which URIs are subscribed and sends
    [notifications/resources/updated] when a subscribed resource changes.
    Uses [Hashtbl] for O(1) lookup. *)

open Mcp_protocol

type t = {
  uris : (string, unit) Hashtbl.t;
}

let create () = { uris = Hashtbl.create 16 }

let subscribe t uri = Hashtbl.replace t.uris uri ()

let unsubscribe t uri = Hashtbl.remove t.uris uri

let notify_updated t ~notify uri =
  if Hashtbl.mem t.uris uri then
    notify (Codec.encode_notification
      "notifications/resources/updated"
      (Some (`Assoc [("uri", `String uri)])))
