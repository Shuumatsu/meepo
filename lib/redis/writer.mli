module Make (Out : Meepo_byte_sink.S) : sig
  val write : Out.t -> Frame.t -> unit
end
