module Message = Message

type t
type submitted = Ready of Operation.outcome list | Pending of Unit_address.t

val create :
  mailbox:Message.t Cores.mailbox ->
  physical_clock:(unit -> int) ->
  bucket_bits:int ->
  recorder:Observer.Recorder.t option ->
  sweep_needed:(unit -> unit) ->
  t

val submit : t -> keys:string list -> Operation.t list -> wake:(unit -> unit) -> submitted
val pop_front_or_wait : t -> string -> wake:(unit -> unit) -> submitted
val poll : t -> Unit_address.t -> Operation.outcome list option
val is_attached : t -> Unit_address.t -> bool
val is_waiter : t -> Unit_address.t -> bool
val cancel_wait : t -> Unit_address.t -> unit
val abandon : t -> Unit_address.t -> unit
val receive : t -> from:Cores.Core_id.t -> Message.t -> unit
val sweep : t -> unit
val needs_sweep : t -> bool
val is_quiescent : t -> bool
val check_invariants : t -> unit
