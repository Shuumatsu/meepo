(** Allocates identifiers that are unique, totally ordered, and strictly increasing per allocator, whatever the monotonic source
    does. Independent uses hold their own allocators and cannot collide. *)

module Id : sig
  type t = private int

  val compare : t -> t -> int
  val equal : t -> t -> bool
  val hash : t -> int
  val to_int : t -> int
end

type t
(** Every operation on an allocator must run on the domain that created it; it holds no atomics, so sharing one across domains
    is a data race. *)

type error = Slot_out_of_range of { slot : int; capacity : int }

val create : layout:Layout.t -> slot:int -> (t, error) result
(** No two live allocators may be given the same [slot]; that is what keeps their identifiers apart. *)

val slot : t -> int
val allocate : t -> Id.t
