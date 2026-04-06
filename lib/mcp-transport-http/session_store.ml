(** Session store with lifecycle, event counter, resumability, and rate limiting.

    Each session tracks initialization state, a monotonic event ID
    counter, a resumability buffer for SSE event replay, and optional
    per-session rate limiters for requests and notifications. *)

type session_state = Created | Initialized

type session = {
  mutable state : session_state;
  event_counter : int Atomic.t;
  resumability : Resumability.t;
  rate_limiter : Rate_limiter.t option;
  notify_limiter : Rate_limiter.t option;
}

type t = {
  sessions : (string, session) Hashtbl.t;
  rate_limit : int option;
  notify_rate_limit : int option;
  max_replay_events : int;
}

let create ?rate_limit ?notify_rate_limit ?(max_replay_events = 100) () =
  { sessions = Hashtbl.create 16; rate_limit; notify_rate_limit; max_replay_events }

let add t =
  let id = Session.generate () in
  Hashtbl.replace t.sessions id {
    state = Created;
    event_counter = Atomic.make 0;
    resumability = Resumability.create ~max_events:t.max_replay_events;
    rate_limiter = (match t.rate_limit with Some r -> Some (Rate_limiter.create ~rate:r) | None -> None);
    notify_limiter = (match t.notify_rate_limit with Some r -> Some (Rate_limiter.create ~rate:r) | None -> None);
  };
  id

let mem t id = Hashtbl.mem t.sessions id

let get_state t id =
  match Hashtbl.find_opt t.sessions id with
  | Some s -> Some s.state
  | None -> None

let set_initialized t id =
  match Hashtbl.find_opt t.sessions id with
  | Some s -> s.state <- Initialized
  | None -> ()

let remove t id = Hashtbl.remove t.sessions id

let next_event_id t id =
  match Hashtbl.find_opt t.sessions id with
  | Some s -> Atomic.fetch_and_add s.event_counter 1 + 1
  | None -> 0

let store_event t id event_id json =
  match Hashtbl.find_opt t.sessions id with
  | Some s -> Resumability.store s.resumability event_id json
  | None -> ()

let replay t id last_event_id =
  match Hashtbl.find_opt t.sessions id with
  | Some s -> Resumability.replay_from s.resumability last_event_id
  | None -> []

let check_rate t id =
  match Hashtbl.find_opt t.sessions id with
  | Some { rate_limiter = Some rl; _ } -> Rate_limiter.check rl
  | _ -> true

let check_notify_rate t id =
  match Hashtbl.find_opt t.sessions id with
  | Some { notify_limiter = Some rl; _ } -> Rate_limiter.check rl
  | _ -> true
