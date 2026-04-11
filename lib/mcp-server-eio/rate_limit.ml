type t = { max_per_burst : int; mutable count : int }

let create ~max_per_burst = { max_per_burst; count = 0 }

let acquire t =
  if t.count < t.max_per_burst then (t.count <- t.count + 1; true)
  else false

let reset t = t.count <- 0
