type _ t =
  | Exists : string -> bool t
  | Kind : string -> Value_kind.t option t
  | Delete : string -> bool t
  | Expire_at : { key : string; deadline : Time.Instant.t } -> bool t
  | Persist : string -> bool t
  | Ttl : string -> Expiry.ttl t

let accesses : type result. result t -> Access_plan.access list =
 fun request ->
  match request with
  | Exists key | Kind key | Ttl key -> [ { Access_plan.key; mode = Read } ]
  | Delete key | Persist key -> [ { Access_plan.key; mode = Write } ]
  | Expire_at { key; _ } -> [ { Access_plan.key; mode = Write } ]
