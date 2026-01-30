module Ticket : sig
  type t

  val equal : t -> t -> bool
  val pp : Format.formatter -> t -> unit
end

type 'a t

val create : unit -> 'a t
val length : 'a t -> int
val is_empty : 'a t -> bool
val insert_with : 'a t -> (Ticket.t -> 'a) -> Ticket.t
val find : 'a t -> Ticket.t -> 'a option
val set : 'a t -> Ticket.t -> 'a -> unit
val remove : 'a t -> Ticket.t -> 'a option
