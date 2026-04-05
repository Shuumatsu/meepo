type t

val create : index_count:int -> t
val mark : t -> Access.t -> bool
val reset : t -> unit
val is_clear : t -> bool
val marks_exactly : t -> Access.t list -> bool
