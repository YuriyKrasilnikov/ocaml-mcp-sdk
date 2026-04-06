(** HTTP request body classification for MCP Streamable HTTP transport.

    Classifies POST body as requests, notifications, responses, or invalid.
    Rejects initialize inside JSON-RPC batches per the specification.
    Responses are a separate category for routing to pending Peer requests. *)

type post_body =
  | Requests of Yojson.Safe.t list
  | Notifications_only of Yojson.Safe.t list
  | Responses of Yojson.Safe.t list
  | Invalid of string

let classify_message json =
  match json with
  | `Assoc fields ->
    (match List.assoc_opt "id" fields, List.assoc_opt "method" fields with
     | Some _, Some _ -> `Request
     | None, Some _ -> `Notification
     | Some _, None -> `Response
     | None, None -> `Invalid)
  | _ -> `Invalid

let has_initialize items =
  List.exists (fun j ->
    match j with
    | `Assoc fields ->
      (match List.assoc_opt "method" fields with
       | Some (`String "initialize") -> true
       | _ -> false)
    | _ -> false
  ) items

let classify_body (body : string) : post_body =
  match Yojson.Safe.from_string body with
  | exception _ -> Invalid "invalid JSON"
  | `List items ->
    if items = [] then Invalid "empty batch"
    else if has_initialize items then Invalid "initialize MUST NOT be part of a batch"
    else
      let has_request = List.exists (fun j -> classify_message j = `Request) items in
      let has_response = List.exists (fun j -> classify_message j = `Response) items in
      if has_request && has_response then Invalid "cannot mix requests and responses in batch"
      else if has_request then Requests items
      else if has_response then Responses items
      else Notifications_only items
  | json ->
    (match classify_message json with
     | `Request -> Requests [json]
     | `Response -> Responses [json]
     | `Notification -> Notifications_only [json]
     | `Invalid -> Invalid "not a JSON-RPC message")
