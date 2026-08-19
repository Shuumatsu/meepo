type t
type bit_operation = And | Or | Xor | Not

type error =
  | Negative_offset
  | Offset_out_of_range
  | Invalid_bit of int
  | Invalid_bit_operation
  | Not_an_integer
  | Integer_overflow
  | Not_a_float

val create : string -> t
val empty : unit -> t
val to_string : t -> string
val length : t -> int

val range : t -> start:int -> stop:int -> string
(** [range] returns the inclusive byte range. Negative bounds count from the end. *)

val append : t -> string -> int

val set_range : t -> offset:int -> string -> (int, error) result
(** [set_range] overwrites bytes at [offset], padding any gap with zero bytes. *)

val get_bit : t -> offset:int -> (int, error) result
(** Bit offsets start at the most significant bit of the first byte. *)

val set_bit : t -> offset:int -> bit:int -> (int, error) result

val bit_count : ?range:int * int -> t -> int
(** The optional bounds select an inclusive range of bytes. *)

val bit_pos : t -> bit:int -> ?range:int * int option -> unit -> (int, error) result
val combine_bits : bit_operation -> t list -> (t, error) result
val incr_by : t -> int64 -> (int64, error) result
val incr_by_float : t -> float -> (float, error) result
