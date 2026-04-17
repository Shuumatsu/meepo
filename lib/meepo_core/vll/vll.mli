module Sort_key = Sort_key

module Mode : sig
  type t = Shared | Exclusive
end

module Access : sig
  type t

  val equal : t -> t -> bool
end

module Registration_id : sig
  type t

  val equal : t -> t -> bool
  val pp : Format.formatter -> t -> unit
end

type 'payload t
type admitted = { id : Registration_id.t; key : Sort_key.t; granted : bool }
type advanced = { granted : bool; unblocked : Registration_id.t option }
type 'payload departed = { key : Sort_key.t; payload : 'payload; granted : Registration_id.t option }
type not_outstanding = Not_outstanding
type 'payload registration = { id : Registration_id.t; key : Sort_key.t; granted : bool; payload : 'payload; access : Access.t }

val max_bucket_bits : int
val create : bucket_bits:int -> 'payload t
val bucket : 'payload t -> int -> int
val access : 'payload t -> (int * Mode.t) list -> Access.t
val grants_at_tail : 'payload t -> Access.t -> bool
val admit : 'payload t -> proposal:Sort_key.t -> Access.t -> 'payload -> anchor_at_tail:(unit -> Sort_key.t) -> admitted
val advance : 'payload t -> Registration_id.t -> Sort_key.t -> (advanced, not_outstanding) result
val depart : 'payload t -> Registration_id.t -> ('payload departed, not_outstanding) result
val sweep : 'payload t -> budget:int -> Registration_id.t list
val needs_sweep : 'payload t -> bool
val find : 'payload t -> Registration_id.t -> 'payload registration option
val is_empty : 'payload t -> bool
val registrations : 'payload t -> 'payload registration list
val suspended_at : 'payload t -> Sort_key.t option
val is_vacant : 'payload t -> bool
val check_invariants : 'payload t -> unit
