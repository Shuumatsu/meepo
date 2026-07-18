type t

val create : Watermarks.t -> core:Watermark_gate.t -> t
val reply : t -> Meepo_core.Redis.Wire.Response.t -> unit
val has_room : t -> bool
val wait_for_room : t -> unit
val flush : t -> unit
val finish_reading : t -> unit
val next_to_send : t -> string option
val confirm_sent : t -> bytes:int -> unit
val discard : t -> unit
