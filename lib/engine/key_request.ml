type _ t = Delete : string -> bool t

let accesses : type result. result t -> Access_plan.access list =
 fun request -> match request with Delete key -> [ { Access_plan.key; mode = Write } ]
