type t = private int

val of_int : int -> t option
val to_int : t -> int
val compare : t -> t -> int
val equal : t -> t -> bool
