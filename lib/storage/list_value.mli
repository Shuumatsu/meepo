type t
type side = Left | Right
type insert_position = Before | After

val create : unit -> t
val of_list : string list -> t
val length : t -> int
val is_empty : t -> bool
val to_list : t -> string list

val push : t -> side -> string list -> unit
(** [push] preserves the order of [elements] at the selected end. *)

val pop : t -> side -> string option

val get : t -> int -> string option
(** [get] and [set] accept negative indices that count from the right. *)

val set : t -> int -> string -> bool

val range : t -> start:int -> stop:int -> string list
(** [range] returns an inclusive range. Negative bounds count from the right. *)

val remove : t -> element:string -> count:int -> int
(** A positive count removes from the left, a negative count from the right, and zero removes every occurrence. *)

val insert : t -> position:insert_position -> pivot:string -> element:string -> bool
val trim : t -> start:int -> stop:int -> unit
val clear : t -> unit
