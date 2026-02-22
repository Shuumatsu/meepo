type t

val create : unprocessed_limit:int -> t
val stash : t -> string -> (unit, Assembly_error.t) result
val next : t -> (Request.t option, Assembly_error.t) result
