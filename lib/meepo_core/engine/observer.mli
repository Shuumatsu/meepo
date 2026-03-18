module Event : sig
  type kind = Executed | Granted | Departed | Popped | Enqueued | Handed_off | Cancelled | Cancel_missed | Pending
  type t = { shard : Cores.Core_id.t; unit : Unit_address.t option; kind : kind }
end

module Recorder : sig
  type t

  val create : unit -> t
  val take : t -> Event.t list
end

type t

val create : here:Cores.Core_id.t -> Recorder.t option -> t
val executed : t -> Unit_address.t option -> unit
val granted : t -> Unit_address.t -> unit
val departed : t -> Unit_address.t -> unit
val popped : t -> Unit_address.t option -> unit
val enqueued : t -> Unit_address.t -> unit
val handed_off : t -> Unit_address.t -> unit
val cancelled : t -> Unit_address.t -> unit
val cancel_missed : t -> Unit_address.t -> unit
val pending : t -> Unit_address.t -> unit
