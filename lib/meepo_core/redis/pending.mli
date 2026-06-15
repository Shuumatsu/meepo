type t
type cancellation = Issued | Ignored
type completion = Completed of Wire.Response.t | Dropped

val blocking_pop :
  (string option, Engine.wrong_type) result Engine.Handle.t -> key:string -> timeout:Command.Blocking_timeout.t -> t

val response : Wire.Response.t Engine.Handle.t -> t
val waits_for_other_connections : t -> bool
val wait_timeout : t -> Command.Blocking_timeout.t option
val expire : t -> t * cancellation
val cancel_for_peer_close : t -> t * cancellation
val poll_reply : t -> completion option
val abandon : t -> unit
