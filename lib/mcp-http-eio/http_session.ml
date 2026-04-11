(** Per-HTTP-session state.

    Each HTTP session has its own MCP Session.t, notification stream
    for GET SSE, resume buffer, and monotonic event ID counter. *)

open Mcp_server_eio

type event = [ `Event of Yojson.Safe.t | `Close ]

type t = {
  session : Session.t;
  notification_stream : event Eio.Stream.t;
  resume : Resume.t;
  mutable next_event_id : int;
  session_id : string;
  created_at : float;
}

let generate_session_id () =
  let buf = Bytes.create 16 in
  let ic = open_in_bin "/dev/urandom" in
  really_input ic buf 0 16;
  close_in ic;
  let hex = Buffer.create 32 in
  Bytes.iter (fun c -> Buffer.add_string hex (Printf.sprintf "%02x" (Char.code c))) buf;
  Buffer.contents hex

let create ~now () =
  { session = Session.create ();
    notification_stream = Eio.Stream.create 256;
    resume = Resume.create ~capacity:1024;
    next_event_id = 1;
    session_id = generate_session_id ();
    created_at = now }

let default_session_timeout = 3600.0

let is_expired t ~now =
  now -. t.created_at > default_session_timeout

let next_event_id t =
  let id = t.next_event_id in
  t.next_event_id <- id + 1;
  string_of_int id
