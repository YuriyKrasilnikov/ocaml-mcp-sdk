(** SSE event formatting and writing.

    Formats events per Server-Sent Events spec:
    event: message\ndata: <json>\nid: <id>\n\n *)

let write_event (oc : Eio.Buf_write.t) ~id ~data =
  Eio.Buf_write.string oc (Printf.sprintf "event: message\ndata: %s\nid: %s\n\n" data id);
  Eio.Buf_write.flush oc

let write_comment (oc : Eio.Buf_write.t) msg =
  Eio.Buf_write.string oc (Printf.sprintf ":%s\n\n" msg);
  Eio.Buf_write.flush oc

let format_event ~id ~data =
  Printf.sprintf "event: message\ndata: %s\nid: %s\n\n" data id

let sse_headers ?(extra = []) () =
  Http.Header.of_list ([
    ("Content-Type", "text/event-stream");
    ("Cache-Control", "no-cache");
    ("Connection", "keep-alive");
  ] @ extra)
