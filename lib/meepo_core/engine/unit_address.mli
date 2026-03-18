type t

val create : coordinator:Cores.Core_id.t -> Slots.Ticket.t -> t
val coordinator : t -> Cores.Core_id.t
val ticket : t -> Slots.Ticket.t
val equal : t -> t -> bool
