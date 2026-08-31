type _ t = Push : { key : string; values : string list } -> int t | Pop : string -> string option t

let accesses : type result. result t -> Access.t list =
 fun request ->
  match request with Push { key; _ } -> [ { Access.key; mode = Write } ] | Pop key -> [ { Access.key; mode = Write } ]
