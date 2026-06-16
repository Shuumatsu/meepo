val command : client_id:int -> Command.t -> Wire.Response.t Engine.Unit.t
val transaction : client_id:int -> Command.t list -> Wire.Response.t Engine.Unit.t
