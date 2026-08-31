(** How the three fields of an identifier divide the available bits.

    Logical timing bits bound how long a process may run before the field overflows; sequence bits bound the burst one core
    absorbs before its logical timing runs ahead of the source; core bits bound how many allocators a space holds. *)

type t
type error = Not_positive of { field : string; bits : int } | Budget_exceeded of { requested : int; available : int }

val usable_bits : int
(** Bits available to the three fields together: [int] is 63 bits wide including its sign, and identifiers stay non-negative so
    that comparing the packed values is the lexicographic order on the triples. *)

val create : logical_timing_bits:int -> sequence_bits:int -> core_bits:int -> (t, error) result

val default : t
(** [logical_timing_bits = 54], [sequence_bits = 4], [core_bits = 4]: 16 allocators, a burst of 16 identifiers per source unit,
    and years of running time. *)

val logical_timing_bits : t -> int
val sequence_bits : t -> int
val core_bits : t -> int
val core_capacity : t -> int
val sequence_capacity : t -> int
