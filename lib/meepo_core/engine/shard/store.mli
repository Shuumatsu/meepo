type t
type pushed = { length : int; created : bool }

val create : unit -> t
val get : t -> string -> (string option, Operation.wrong_type) result
val set : t -> string -> string -> unit
val delete : t -> string -> bool
val push_back : t -> string -> string list -> (pushed, Operation.wrong_type) result
val pop_front : t -> string -> (string option, Operation.wrong_type) result
