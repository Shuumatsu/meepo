type mode = Read | Write
type access = { key : string; mode : mode }
type occurrence = { position : int; key : string; mode : mode; shard : Shard_id.t }
type shard_access = { shard : Shard_id.t; accesses : access list }
type t

val create : Router.t -> access list -> t
val occurrences : t -> occurrence list
val participants : t -> Shard_id.t list
val for_shard : t -> Shard_id.t -> shard_access option
val is_single_shard : t -> bool
