type t
type error = Invalid_type_byte of char | Invalid_length | Invalid_integer | Missing_terminator | Too_large

val create : ?max_bulk_length:int -> ?max_elements:int -> unit -> t
val feed : t -> string -> unit
val feed_cstruct : t -> Cstruct.t -> unit

val next : t -> (Resp.t option, error) result
(** [Ok None] reports that the buffered bytes do not yet hold a complete value. An error leaves the reader unusable. *)
