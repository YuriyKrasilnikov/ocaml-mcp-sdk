type recv_result =
  | Message of Yojson.Safe.t
  | Parse_error of string
  | Closed

type send_result = (unit, string) result
