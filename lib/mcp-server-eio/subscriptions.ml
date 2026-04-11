type t = { uris : (string, unit) Hashtbl.t }
let create () = { uris = Hashtbl.create 16 }
let subscribe t uri = Hashtbl.replace t.uris uri ()
let unsubscribe t uri = Hashtbl.remove t.uris uri
let is_subscribed t uri = Hashtbl.mem t.uris uri
