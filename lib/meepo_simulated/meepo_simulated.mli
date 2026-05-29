type t

val default_bucket_bits : int
val create : ?bucket_bits:int -> ?recorder:Meepo_core.Engine.Recorder.t -> int -> t
val count : t -> int
val engine : t -> int -> Meepo_core.Engine.t
val advance_clock : t -> int -> micros:int -> unit
val busy_channels : t -> (int * int) list
val deliver : t -> from:int -> to_:int -> Meepo_core.Engine.Message.Kind.t option
val settle : t -> unit
val are_quiescent : t -> bool
val check_invariants : t -> unit
val key_on : cores:int -> shard:int -> string -> string
