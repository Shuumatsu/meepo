type _ t = Delete : string -> bool t

let accesses : type result. result t -> Access.t list =
 fun request -> match request with Delete key -> [ { Access.key; mode = Write } ]
