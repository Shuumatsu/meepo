type t

val create : Watermarks.t -> t
val used : t -> int
val is_open : t -> bool
val charge : t -> int -> unit
val release : t -> int -> unit
val wait_for_admission : t -> unit
