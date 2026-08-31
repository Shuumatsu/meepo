type _ t = Push : { key : string; values : string list } -> int t | Pop : string -> string option t

let accesses : type result. result t -> Access_plan.access list =
 fun request ->
  match request with
  | Push { key; _ } -> [ { Access_plan.key; mode = Write } ]
  | Pop key -> [ { Access_plan.key; mode = Write } ]
