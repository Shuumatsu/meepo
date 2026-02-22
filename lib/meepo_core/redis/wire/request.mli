type t = { name : string; arguments : string list }

val max_bulk_length : int
val encode : Buffer.t -> string list -> unit
