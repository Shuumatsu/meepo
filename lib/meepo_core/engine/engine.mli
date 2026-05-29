type wrong_type = Operation.wrong_type = Wrong_type

module Unit : sig
  type 'a t

  val get : string -> (string option, wrong_type) result t
  val set : string -> string -> unit t
  val delete : string -> bool t
  val push_back : string -> string list -> (int, wrong_type) result t
  val pop_front : string -> (string option, wrong_type) result t
  val return : 'a -> 'a t
  val map : ('a -> 'b) -> 'a t -> 'b t
  val both : 'a t -> 'b t -> ('a * 'b) t
  val all : 'a t list -> 'a list t
end

module Unit_tag : sig
  type t

  val equal : t -> t -> bool
end

module Message : sig
  type t

  module Kind : sig
    type t =
      | Execute
      | Pop_front_or_wait
      | Admit
      | Advance
      | Proceed
      | Depart
      | Cancel
      | Executed
      | Pop
      | Verdict_granted
      | Verdict_queued
      | Granted
      | Cancelled
      | Handed_off
  end

  val kind : t -> Kind.t
end

module Event : sig
  type kind = Executed | Granted | Departed | Popped | Enqueued | Handed_off | Cancelled | Cancel_missed | Pending
  type t = { shard : Cores.Core_id.t; unit : Unit_tag.t option; kind : kind }
end

module Recorder : sig
  type t

  val create : unit -> t
  val take : t -> Event.t list
end

module Handle : sig
  type 'a t

  val poll : 'a t -> 'a option
  val is_waiter : 'a t -> bool
  val cancel_wait : 'a t -> unit
  val abandon : 'a t -> unit
end

type t
type 'a submitted = Ready of 'a | Pending of 'a Handle.t

val single_core : ?recorder:Recorder.t -> unit -> t

val on_core :
  mailbox:Message.t Cores.mailbox ->
  physical_clock:(unit -> int) ->
  bucket_bits:int ->
  ?recorder:Recorder.t ->
  ?sweep_needed:(unit -> unit) ->
  unit ->
  t

val submit : t -> wake:(unit -> unit) -> 'a Unit.t -> 'a submitted
val pop_front_or_wait : t -> wake:(unit -> unit) -> string -> (string option, wrong_type) result submitted
val receive : t -> from:Cores.Core_id.t -> Message.t -> unit
val sweep : t -> unit
val needs_sweep : t -> bool
val is_quiescent : t -> bool
val check_invariants : t -> unit
val shard_of : string -> cores:int -> Cores.Core_id.t
