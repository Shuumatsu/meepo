(** Which shards a request's accesses land on, and what each of them is asked to touch.

    Accesses are kept twice over: [occurrences] in the order the request listed them, so a reply can be assembled position by
    position, and [for_shard] deduplicated per shard, each key carrying the strongest mode it was asked for. *)

type occurrence = { position : int; key : string; mode : Meepo_engine.Access.mode; shard : Meepo_engine.Shard_id.t }
type shard_access = { shard : Meepo_engine.Shard_id.t; accesses : Meepo_engine.Access.t list }
type t

val create : Meepo_engine.Router.t -> Meepo_engine.Access.t list -> t
val occurrences : t -> occurrence list

val participants : t -> Meepo_engine.Shard_id.t list
(** Ordered by shard, each appearing once. *)

val for_shard : t -> Meepo_engine.Shard_id.t -> shard_access option
val is_single_shard : t -> bool
