type _ t = Delete : string -> bool t

val accesses : 'a t -> Access_plan.access list
