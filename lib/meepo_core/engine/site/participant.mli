type t
type reports = (Unit_address.t * Message.report) list

type registrant

val on_shard : Unit_address.t Shard.t -> registrant Vll.t -> t
val admits : t -> Operation.t list -> bool
val admits_pop : t -> string -> bool
val run_locally : t -> Observer.t -> Operation.t list -> Operation.outcome list * reports
val pop_locally : t -> Observer.t -> string -> (string, Operation.wrong_type) result option
val wait : t -> Observer.t -> Unit_address.t -> string -> reports
val serve : t -> Clock.t -> Observer.t -> Unit_address.t -> Message.request -> reports
val sweep : t -> Observer.t -> reports
val needs_sweep : t -> bool
val is_quiescent : t -> bool
val check_invariants : t -> unit
