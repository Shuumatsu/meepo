type _ t =
  | Probe : Blocking.target list -> Blocking.probe t
  | Attempt_local : Blocking.operation -> Blocking.attempt t
  | Register : { operation : Operation_id.t; targets : Blocking.target list } -> Blocking.registration t
  | Rearm : Operation_id.t -> Blocking.rearm t
  | Unregister : Operation_id.t -> bool t

val accesses : 'a t -> Access_plan.access list
