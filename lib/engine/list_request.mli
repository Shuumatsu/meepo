type _ t = Push : { key : string; values : string list } -> int t | Pop : string -> string option t

val accesses : 'a t -> Access_plan.access list
