type t

val route : Operation.t list -> cores:int -> t
val shards : t -> Cores.Core_id.t list
val shard : t -> int -> Cores.Core_id.t
val part_count : t -> int
val part_on : t -> Cores.Core_id.t -> int
val part : t -> Operation.t list -> int -> Operation.t list
val reassemble : t -> Operation.outcome list list -> Operation.outcome list
