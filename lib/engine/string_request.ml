type _ t = Get : string -> string option t | Set : { key : string; value : string } -> unit t

let accesses : type result. result t -> Access.t list =
 fun request ->
  match request with Get key -> [ { Access.key; mode = Read } ] | Set { key; _ } -> [ { Access.key; mode = Write } ]
