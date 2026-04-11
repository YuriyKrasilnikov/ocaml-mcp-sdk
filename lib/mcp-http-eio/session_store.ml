(** Thread-safe session store.

    Maps session_id strings to Http_session.t.
    All operations protected by Eio.Mutex for concurrent fiber access. *)

type t = {
  sessions : (string, Http_session.t) Hashtbl.t;
  mutex : Eio.Mutex.t;
}

let create () =
  { sessions = Hashtbl.create 16; mutex = Eio.Mutex.create () }

let find t session_id =
  Eio.Mutex.use_rw ~protect:false t.mutex (fun () ->
    Hashtbl.find_opt t.sessions session_id)

let add t (http_session : Http_session.t) =
  Eio.Mutex.use_rw ~protect:false t.mutex (fun () ->
    Hashtbl.replace t.sessions http_session.session_id http_session)

let remove t session_id =
  Eio.Mutex.use_rw ~protect:false t.mutex (fun () ->
    Hashtbl.remove t.sessions session_id)
