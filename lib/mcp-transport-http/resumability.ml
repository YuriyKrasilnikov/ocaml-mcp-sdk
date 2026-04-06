(** SSE event replay buffer for connection resumability.

    Stores the last N events in a ring buffer, indexed by
    monotonic event ID. Clients reconnecting with [Last-Event-ID]
    receive all events after that ID. *)

type entry = {
  id : int;
  json : Yojson.Safe.t;
}

type t = {
  buffer : entry option array;
  max_events : int;
  mutable write_pos : int;
}

let create ~max_events =
  { buffer = Array.make max_events None;
    max_events;
    write_pos = 0 }

let store t id json =
  t.buffer.(t.write_pos mod t.max_events) <- Some { id; json };
  t.write_pos <- t.write_pos + 1

let replay_from t last_event_id =
  let entries = Array.to_list t.buffer
    |> List.filter_map Fun.id
    |> List.filter (fun e -> e.id > last_event_id)
    |> List.sort (fun a b -> Int.compare a.id b.id)
  in
  List.map (fun e -> (e.json, e.id)) entries
