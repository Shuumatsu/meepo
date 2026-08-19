type t

val create : unit -> t

val register :
  t ->
  keyspace:Keyspace.t ->
  now:Time.Instant.t ->
  operation:Operation_id.t ->
  targets:Blocking.target list ->
  Blocking.registration

val rearm : t -> keyspace:Keyspace.t -> now:Time.Instant.t -> Operation_id.t -> Blocking.rearm
val unregister : t -> Operation_id.t -> bool

val notify_changed :
  t -> keyspace:Keyspace.t -> now:Time.Instant.t -> shard:Shard_id.t -> string list -> Blocking.notification list
