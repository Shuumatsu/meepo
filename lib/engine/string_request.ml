type _ t = Get : string -> string option t | Set : { key : string; value : string } -> unit t

let accesses : type result. result t -> Access_plan.access list =
 fun request ->
  match request with Get key -> [ { Access_plan.key; mode = Read } ] | Set { key; _ } -> [ { Access_plan.key; mode = Write } ]
