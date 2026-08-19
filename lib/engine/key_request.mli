type _ t =
  | Exists : string -> bool t
  | Kind : string -> Value_kind.t option t
  | Delete : string -> bool t
  | Expire_at : { key : string; deadline : Time.Instant.t } -> bool t
  | Persist : string -> bool t
  | Ttl : string -> Expiry.ttl t

val accesses : 'a t -> Access_plan.access list
