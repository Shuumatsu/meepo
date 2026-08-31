type t

val create : unit -> t
val length : t -> int
val is_empty : t -> bool

val push : t -> string list -> unit
(** [push] appends the elements at the back, preserving their order. *)

val pop : t -> string option
(** [pop] removes and returns the element at the front. *)
