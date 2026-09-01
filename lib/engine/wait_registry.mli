type t

val create : unit -> t
val register : t -> store:Meepo_storage.Store.t -> operation:Operation_id.t -> key:string -> Blocking.registration
val rearm : t -> store:Meepo_storage.Store.t -> Operation_id.t -> Blocking.rearm
val unregister : t -> Operation_id.t -> bool
val notify_changed : t -> store:Meepo_storage.Store.t -> shard:Shard_id.t -> string -> Blocking.notification list
