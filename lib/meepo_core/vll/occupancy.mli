type t

val create : index_count:int -> t
val contention : t -> int -> int
val conflicts : t -> Access.t -> bool
val occupy : t -> Access.t -> unit
val release : t -> Access.t -> unit
val is_vacant : t -> bool
val counts_exactly : t -> Access.t list -> bool
