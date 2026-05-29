type 'a t

val get : string -> (string option, Operation.wrong_type) result t
val set : string -> string -> unit t
val delete : string -> bool t
val push_back : string -> string list -> (int, Operation.wrong_type) result t
val pop_front : string -> (string option, Operation.wrong_type) result t
val return : 'a -> 'a t
val map : ('a -> 'b) -> 'a t -> 'b t
val both : 'a t -> 'b t -> ('a * 'b) t
val all : 'a t list -> 'a list t
val operations : 'a t -> Operation.t list
val decode : 'a t -> Operation.outcome list -> 'a

val keys : 'a t -> string list
