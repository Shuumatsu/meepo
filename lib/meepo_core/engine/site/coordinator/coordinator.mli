type t
type effects = { requests : (Cores.Core_id.t * Message.request) list; wakes : (unit -> unit) list }

val create : here:Cores.Core_id.t -> cores:int -> t
val insert_unit : t -> Clock.t -> Observer.t -> Operation.t list -> wake:(unit -> unit) -> Unit_address.t * effects

val request_pop_front_or_wait :
  t -> Observer.t -> shard:Cores.Core_id.t -> string -> wake:(unit -> unit) -> Unit_address.t * effects

val insert_pop_front_or_wait : t -> Observer.t -> shard:Cores.Core_id.t -> wake:(unit -> unit) -> Unit_address.t
val accept : t -> Clock.t -> from:Cores.Core_id.t -> Unit_address.t -> Message.report -> effects
val poll : t -> Unit_address.t -> Operation.outcome list option
val is_attached : t -> Unit_address.t -> bool
val is_waiter : t -> Unit_address.t -> bool
val cancel_wait : t -> Unit_address.t -> effects
val abandon : t -> Unit_address.t -> effects
val is_empty : t -> bool
