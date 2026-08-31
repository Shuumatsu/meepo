type _ t = Get : string -> string option t | Set : { key : string; value : string } -> unit t

val accesses : 'a t -> Access_plan.access list
