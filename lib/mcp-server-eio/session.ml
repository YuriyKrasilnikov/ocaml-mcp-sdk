type t = {
  lifecycle : Lifecycle.t;
  used_ids : (Mcp_protocol.Id.t, unit) Hashtbl.t;
  cancel : Cancel.t;
  tool_rate : Rate_limit.t;
  log_rate : Rate_limit.t;
  progress_rate : Rate_limit.t;
}

let create () = {
  lifecycle = Lifecycle.create ();
  used_ids = Hashtbl.create 64;
  cancel = Cancel.create ();
  tool_rate = Rate_limit.create ~max_per_burst:50;
  log_rate = Rate_limit.create ~max_per_burst:50;
  progress_rate = Rate_limit.create ~max_per_burst:50;
}
