type _ t =
  | Register : { operation : Operation_id.t; key : string } -> Blocking.registration t
  | Rearm : Operation_id.t -> Blocking.rearm t
  | Unregister : Operation_id.t -> bool t

val accesses : 'a t -> Access_plan.access list
