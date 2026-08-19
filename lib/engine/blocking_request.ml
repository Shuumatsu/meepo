type _ t =
  | Probe : Blocking.target list -> Blocking.probe t
  | Attempt_local : Blocking.operation -> Blocking.attempt t
  | Register : { operation : Operation_id.t; targets : Blocking.target list } -> Blocking.registration t
  | Rearm : Operation_id.t -> Blocking.rearm t
  | Unregister : Operation_id.t -> bool t

let target_access mode target = { Access_plan.key = Blocking.key target; mode }

let operation_accesses = function
  | Blocking.Pop { keys; _ } -> List.map (fun key -> { Access_plan.key; mode = Write }) keys
  | Move { source; destination; _ } ->
      [ { Access_plan.key = source; mode = Write }; { Access_plan.key = destination; mode = Write } ]

let accesses : type result. result t -> Access_plan.access list =
 fun request ->
  match request with
  | Probe targets | Register { targets; _ } -> List.map (target_access Access_plan.Read) targets
  | Attempt_local operation -> operation_accesses operation
  | Rearm _ | Unregister _ -> []
