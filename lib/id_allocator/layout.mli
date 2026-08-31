(** How the fields of an identifier divide the available bits.

    Logical timing bits bound how long a process may run before the field overflows, sequence bits the burst one allocator
    absorbs before its logical timing runs ahead of the source, slot bits how many allocators there may be. *)

type t

type error =
  | Negative of { field : string; bits : int }
  | No_advancing_field  (** The slot field takes every bit, so every allocation would return the same identifier. *)
  | Budget_exceeded of { requested : int; available : int }

val usable_bits : int
(** One less than {!Stdlib.Sys.int_size}: identifiers stay non-negative so that comparing them compares their fields in order.
*)

val create : sequence_bits:int -> slot_bits:int -> (t, error) result
(** Logical timing takes whatever the other two leave, holding the top bits of the source. Leaving it nothing stops an allocator
    reading the source at all, at the cost of any ordering between allocators. *)

val untimed : slot_bits:int -> (t, error) result
(** Leaves logical timing nothing and the sequence everything the slot field does not take. Identifiers stay unique, totally
    ordered and strictly increasing per allocator; allocators no longer order against each other by time. *)

val default : t
(** [sequence_bits = 4] and [slot_bits = 4]: 16 allocators, a burst of 16 per source unit, years of running time. *)

val logical_timing_bits : t -> int
val sequence_bits : t -> int
val slot_bits : t -> int
val slot_capacity : t -> int
val sequence_capacity : t -> int
