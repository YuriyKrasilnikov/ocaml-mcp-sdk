(** Resumable SSE event buffer.

    Ring buffer storing recent events with stream_id.
    Replay filters by stream_id to comply with M-TR-24:
    "MUST NOT replay events from a different stream." *)

type entry = {
  stream_id : string;
  event_id : string;
  data : string;
}

type t = {
  buffer : entry option array;
  mutable write_pos : int;
  capacity : int;
}

let create ~capacity =
  { buffer = Array.make capacity None;
    write_pos = 0;
    capacity }

let store t ~stream_id ~event_id ~data =
  t.buffer.(t.write_pos mod t.capacity) <- Some { stream_id; event_id; data };
  t.write_pos <- t.write_pos + 1

let replay t ~stream_id ~from_id =
  let from_int = try int_of_string from_id with _ -> 0 in
  let result = ref [] in
  let start = max 0 (t.write_pos - t.capacity) in
  for i = start to t.write_pos - 1 do
    match t.buffer.(i mod t.capacity) with
    | Some entry ->
      if entry.stream_id = stream_id then begin
        let eid = try int_of_string entry.event_id with _ -> 0 in
        if eid > from_int then
          result := entry :: !result
      end
    | None -> ()
  done;
  List.rev !result
