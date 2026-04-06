(** Filtered logging via notify.

    Wraps a [notify] function with a minimum severity level.
    Messages below the current level are silently dropped.
    The level can be changed at runtime via [set_level].
    Uses [Atomic.t] for thread-safe level access in eio contexts. *)

open Mcp_protocol

type t = {
  notify : Yojson.Safe.t -> unit;
  level : Logging_level.t Atomic.t;
}

let create ~notify ~level = { notify; level = Atomic.make level }

let set_level t level = Atomic.set t.level level

let send t ~level ?logger ~data () =
  if Logging_level.to_int level <= Logging_level.to_int (Atomic.get t.level) then
    t.notify (Logging.yojson_of_notification { level; logger; data })
