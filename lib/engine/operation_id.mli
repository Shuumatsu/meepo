type t = private int64
type error = Negative

val of_int64 : int64 -> (t, error) result
val to_int64 : t -> int64
val compare : t -> t -> int
val equal : t -> t -> bool
