type _ t =
  | Register : { operation : Operation_id.t; key : string } -> Blocking.registration t
  | Rearm : Operation_id.t -> Blocking.rearm t
  | Unregister : Operation_id.t -> bool t

let accesses : type result. result t -> Access_plan.access list =
 fun request -> match request with Register { key; _ } -> [ { Access_plan.key; mode = Read } ] | Rearm _ | Unregister _ -> []
