type 'a t
type 'a node

val create : unit -> 'a t
val is_empty : 'a t -> bool
val first : 'a t -> 'a node option
val last : 'a t -> 'a node option
val next : 'a node -> 'a node option
val previous : 'a node -> 'a node option
val value : 'a node -> 'a
val add_last : 'a t -> 'a -> 'a node
val insert_before : 'a t -> 'a node option -> 'a -> 'a node
val remove : 'a t -> 'a node -> unit
val move_before : 'a t -> 'a node -> 'a node option -> unit
val to_list : 'a t -> 'a list
