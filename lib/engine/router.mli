type t
type error = Invalid_shard_count of int

val create : shard_count:int -> (t, error) result
val shard_ids : t -> Shard_id.t list
val route : t -> string -> Shard_id.t
val contains : t -> Shard_id.t -> bool
