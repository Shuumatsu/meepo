module Make (Out : Byte_sink.S) : sig
  val write : Out.t -> Resp.t -> unit
end

val to_buffer : Buffer.t -> Resp.t -> unit
val to_string : Resp.t -> string
