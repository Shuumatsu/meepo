type t
type inverted = { high : int; low : int }

val create : high:int -> low:int -> (t, inverted) result
val split : t -> shares:int -> (t, inverted) result
val admits : t -> was_open:bool -> used:int -> bool
