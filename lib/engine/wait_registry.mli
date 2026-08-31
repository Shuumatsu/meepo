type t

val create : unit -> t
val register : t -> store:Store.t -> operation:Operation_id.t -> key:string -> Blocking.registration
val rearm : t -> store:Store.t -> Operation_id.t -> Blocking.rearm
val unregister : t -> Operation_id.t -> bool
val notify_changed : t -> store:Store.t -> shard:Shard_id.t -> string -> Blocking.notification list
