type handled = Replied of Wire.Response.t | Awaiting of Pending.t

val handle_request : Wire.Request.t -> Session.t -> engine:Engine.t -> wake:(unit -> unit) -> Session.t * handled
