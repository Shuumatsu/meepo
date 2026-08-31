(** How the three fields of an identifier divide the available bits.

    Logical timing bits bound how long a process may run before the field overflows; sequence bits bound the burst one core
    absorbs before its logical timing runs ahead of the source; core bits bound how many allocators a space holds. *)

type t

type error =
  | Negative of { field : string; bits : int }
  | No_advancing_field
      (** The core field takes every bit, leaving neither logical timing nor the sequence one to advance, so every allocation
          would return the same identifier. *)
  | Budget_exceeded of { requested : int; available : int }

val usable_bits : int
(** Bits available to the three fields together: one less than {!Stdlib.Sys.int_size}, since identifiers stay non-negative so
    that comparing the packed values is the lexicographic order on the triples. *)

val create : sequence_bits:int -> core_bits:int -> (t, error) result
(** Logical timing takes whatever the other two leave, since it holds the top bits of the source and there is no reason to leave
    any of them out.

    Giving the two fields all of {!usable_bits} leaves logical timing nothing, and an allocator then never reads the source.
    Identifiers stay unique, totally ordered and strictly increasing per allocator, but two allocators no longer order against
    each other by time. *)

val default : t
(** [sequence_bits = 4] and [core_bits = 4]: 16 allocators, a burst of 16 identifiers per source unit, and years of running
    time. *)

val logical_timing_bits : t -> int
val sequence_bits : t -> int
val core_bits : t -> int
val core_capacity : t -> int
val sequence_capacity : t -> int
