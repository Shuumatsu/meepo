val ok : Wire.Response.t
val queued : Wire.Response.t
val error : Wire.Error_reply.t -> Wire.Response.t
val value : (string option, Engine.wrong_type) result -> Wire.Response.t
val value_or_null : (string option, Engine.wrong_type) result -> Wire.Response.t
val length : (int, Engine.wrong_type) result -> Wire.Response.t
val count : bool list -> Wire.Response.t
val blocking_pop : string -> (string option, Engine.wrong_type) result -> Wire.Response.t
val pong : string option -> Wire.Response.t
val hello : client_id:int -> Wire.Response.t
