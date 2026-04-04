type mode = Shared | Exclusive
type t

val max_bucket_bits : int
val bucket : bucket_bits:int -> int -> int
val index_count : bucket_bits:int -> int
val of_accesses : bucket_bits:int -> (int * mode) list -> t
val equal : t -> t -> bool
val length : t -> int
val iter : (int -> unit) -> t -> unit
val exists : (int -> bool) -> t -> bool
val conflicts : t -> t -> bool
val conflicts_with_index : t -> int -> bool
val contenders : int -> int list
