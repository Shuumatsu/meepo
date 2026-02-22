type t

val create : limit:int -> t
val length : t -> int
val get : t -> int -> char
val sub : t -> offset:int -> length:int -> string
val append : t -> string -> (unit, [ `Limit_exceeded ]) result
val consume : t -> int -> unit
