(** Byte output as seen by an encoder.

    Encoders are written against this signature so that an encoder library stays free of any IO dependency, and a provider
    supplies whatever buffer the bytes end up in. The operations are plain appends, so an encoder written against it has no way
    to suspend.

    They carry {!Stdlib.Buffer}'s names and types, so a [Buffer.t] is a provider as it stands. *)
module type S = sig
  type t

  val add_char : t -> char -> unit
  val add_string : t -> string -> unit
end
