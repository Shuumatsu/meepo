(** Byte output as seen by an encoder.

    Encoders are written against this signature so that the protocol library
    stays free of any IO dependency: the operations are plain appends, and a
    provider supplies whatever buffer the bytes end up in. *)
module type S = sig
  type t

  val char : t -> char -> unit
  val string : t -> string -> unit
end
