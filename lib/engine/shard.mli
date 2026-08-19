type t
type create_error = Unknown_shard of Shard_id.t
type rejection = Called_from_non_owner_domain | Key_owned_by_other_shard of { key : string; owner : Shard_id.t }
type 'a execution = { outcome : ('a, Error.t) result; notifications : Blocking.notification list }
type 'a response = Rejected of rejection | Executed of 'a execution

val create : router:Router.t -> id:Shard_id.t -> (t, create_error) result
val id : t -> Shard_id.t
val execute : t -> now:Time.Instant.t -> 'a Local_request.t -> 'a response
val next_expiry : t -> (Time.Instant.t option, rejection) result
val expire_due : t -> now:Time.Instant.t -> limit:int -> (int, rejection) result
