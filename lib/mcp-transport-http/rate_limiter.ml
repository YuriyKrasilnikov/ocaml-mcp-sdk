(** Token bucket rate limiter.

    Limits requests to [rate] per second. Tokens refill continuously
    based on elapsed time. *)

type t = {
  rate : float;
  max_tokens : float;
  mutable tokens : float;
  mutable last_refill : float;
}

let create ~rate =
  let r = float_of_int rate in
  { rate = r; max_tokens = r; tokens = r; last_refill = Unix.gettimeofday () }

let refill t =
  let now = Unix.gettimeofday () in
  let elapsed = now -. t.last_refill in
  t.tokens <- Float.min t.max_tokens (t.tokens +. elapsed *. t.rate);
  t.last_refill <- now

let check t =
  refill t;
  if t.tokens >= 1.0 then begin
    t.tokens <- t.tokens -. 1.0;
    true
  end else
    false
