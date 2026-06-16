type t
type step = Replied of Wire.Response.t | Awaiting | Exhausted
type cancellation = Pending.cancellation = Issued | Ignored
type completion = Pending.completion = Completed of Wire.Response.t | Dropped

val create :
  engine:Engine.t ->
  wake:(unit -> unit) ->
  client_id:int ->
  transaction_queue:Session.Limits.t ->
  unprocessed_input_limit:int ->
  t

val stash : t -> string -> (unit, Wire.Assembly_error.t) result
val step : t -> (step, Wire.Assembly_error.t) result
val poll_reply : t -> completion option
val expire : t -> cancellation
val half_close : t -> cancellation
val is_half_closed : t -> bool
val waits_for_other_connections : t -> bool
val wait_timeout : t -> Command.Blocking_timeout.t option
val abandon : t -> unit
