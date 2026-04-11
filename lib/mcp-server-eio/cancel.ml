open Mcp_protocol

type t = { scopes : (Id.t, Eio.Cancel.t) Hashtbl.t }

let create () = { scopes = Hashtbl.create 16 }

let register t id scope = Hashtbl.replace t.scopes id scope

let cancel t id reason =
  match Hashtbl.find_opt t.scopes id with
  | None -> ()
  | Some scope ->
    Hashtbl.remove t.scopes id;
    let msg = match reason with Some r -> r | None -> "cancelled" in
    (try Eio.Cancel.cancel scope (Failure msg) with Invalid_argument _ -> ())

let unregister t id = Hashtbl.remove t.scopes id
