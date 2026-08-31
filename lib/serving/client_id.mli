type t = private int

val to_int : t -> int
val compare : t -> t -> int
val equal : t -> t -> bool
val pp : Format.formatter -> t -> unit

module Internal : sig
  val fresh : unit -> t
end
