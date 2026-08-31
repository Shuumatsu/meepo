(** Allocates identifiers that are unique, totally ordered, and strictly increasing.

    An identifier is [(logical_timing, sequence, core_id)] packed into one non-negative [int]. Logical timing comes from a
    monotonic source shared by the whole process; the sequence separates identifiers a core allocates within one unit of it,
    advancing logical timing on its own once it is full; the core id separates allocators.

    One allocator per core id, and no allocator writes state any other reads, so allocators never contend and their identifiers
    stay unique however they interleave. Uniqueness, the total order, and strict increase per allocator hold whatever the source
    does, including standing still.

    Independent uses each create their own allocators and cannot interfere. Where identifiers of two uses must not be confused,
    the use wraps {!Id.t} in its own abstract type. *)

module Id : sig
  type t = private int
  (** The fields are ordered so that {!compare} is the lexicographic order on the triple. *)

  val compare : t -> t -> int
  val equal : t -> t -> bool
  val hash : t -> int
  val to_int : t -> int
  val logical_timing : layout:Layout.t -> t -> int
  val sequence : layout:Layout.t -> t -> int
  val core_id : layout:Layout.t -> t -> int
end

type t
(** Every operation on an allocator must run on the domain that created it; it holds no atomics, so sharing one across domains
    is a data race. *)

type error = Core_id_out_of_range of { core_id : int; capacity : int }

val create : layout:Layout.t -> core_id:int -> (t, error) result
(** [core_id] separates this allocator's identifiers from those of every other allocator sharing the identifier space, so no two
    live allocators of a space may be given the same one. *)

val core_id : t -> int

val allocate : t -> Id.t
(** Strictly greater than every identifier this allocator returned before, and distinct from every identifier another allocator
    of the same space returns.

    A layout without a logical timing field makes this a counter that does not read the source. *)
