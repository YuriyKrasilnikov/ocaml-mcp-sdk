open Mcp_protocol

type t = {
  request_id : Id.t;
  progress_token : Id.t option;
  send_notification : Yojson.Safe.t -> unit;
  is_cancelled : unit -> bool;
  meta : Yojson.Safe.t option;
  mutable last_progress : float;
}

let create ~request_id ?progress_token ~send_notification ~is_cancelled ?meta () =
  { request_id; progress_token; send_notification; is_cancelled; meta;
    last_progress = Float.neg_infinity }

let report_progress t ~progress ?total ?message () =
  match t.progress_token with
  | None -> ()
  | Some token ->
    if progress <= t.last_progress then ()
    else begin
      t.last_progress <- progress;
      let p = { Progress.token; progress; total; message } in
      t.send_notification (Progress.yojson_of_notification p)
    end

let log t ~level ?logger ~data () =
  t.send_notification
    (Logging.yojson_of_notification { level; logger; data })

let is_cancelled t = t.is_cancelled ()
