module Timestamp = Runtime_events.Timestamp

(* Converting inside keeps the int64 within one expression: it never crosses a function boundary and never lands in a global, so
   it cannot be boxed whether or not the inliner obliges. *)
let[@inline] ticks () = Timestamp.(get_current () |> to_int64) |> Int64.to_int
let baseline = ticks ()
let[@inline] now () = ticks () - baseline
