type t
type create_error = Unknown_shard of Shard_id.t
type rejection = Called_from_non_owner_domain | Key_owned_by_other_shard of { key : string; owner : Shard_id.t }
type 'a execution = { outcome : ('a, Meepo_storage.Store.error) result; notifications : Blocking.notification list }
type 'a response = Rejected of rejection | Executed of 'a execution

val create : router:Router.t -> id:Shard_id.t -> (t, create_error) result
val id : t -> Shard_id.t
val get : t -> string -> string option response
val set : t -> key:string -> value:string -> unit response
val delete : t -> string -> bool response
val push : t -> key:string -> values:string list -> int response
val pop : t -> string -> string option response
val register_wait : t -> operation:Operation_id.t -> key:string -> Blocking.registration response
val rearm_wait : t -> Operation_id.t -> Blocking.rearm response
val unregister_wait : t -> Operation_id.t -> bool response
