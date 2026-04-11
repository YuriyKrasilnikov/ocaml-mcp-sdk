open Mcp_protocol

let json s = Yojson.Safe.from_string s

let is_error = function Ok _ -> false | Error _ -> true

let check_request_method msg expected decoded =
  match decoded with
  | Ok (Message.Request (_, m)) ->
    let name = match m with
      | Message.Initialize _ -> "initialize"
      | Message.Ping -> "ping"
      | Message.Tools_list _ -> "tools/list"
      | Message.Tools_call _ -> "tools/call"
      | Message.Resources_list _ -> "resources/list"
      | Message.Resources_read _ -> "resources/read"
      | Message.Resources_templates_list _ -> "resources/templates/list"
      | Message.Resources_subscribe _ -> "resources/subscribe"
      | Message.Resources_unsubscribe _ -> "resources/unsubscribe"
      | Message.Prompts_list _ -> "prompts/list"
      | Message.Prompts_get _ -> "prompts/get"
      | Message.Completion_complete _ -> "completion/complete"
      | Message.Logging_set_level _ -> "logging/setLevel"
      | Message.Unknown m -> m
    in
    Alcotest.(check string) msg expected name
  | Ok _ -> Alcotest.fail (msg ^ ": not a Request")
  | Error e -> Alcotest.fail (msg ^ ": decode error: " ^ e)
