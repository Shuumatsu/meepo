(** The write end of a connection.

    Frames may be submitted from any fiber: {!write} contains no suspension
    point, so a frame can never be interleaved with one from another fiber.
    All fibers writing to a sink must belong to the domain that owns it. *)

type t
type error = Output_limit_exceeded | Closed

(** Byte output as seen by an encoder.

    Only plain buffer appends are exposed, so an encoder written against this
    signature has no way to suspend. *)
module Bytes_out : sig
  type t

  val char : t -> char -> unit
  val string : t -> string -> unit
end

val write : t -> (Bytes_out.t -> unit) -> (unit, error) result
(** [write t fill] appends the one complete frame written by [fill].

    [fill] must not suspend. Suspending inside it lets another fiber append to
    the same buffer mid-frame; a re-entrancy check turns that into
    [Invalid_argument] at the interleaving write rather than a corrupted stream. *)

val pending_bytes : t -> int
(** Bytes appended but not yet written to the socket. *)

module Internal : sig
  val create : writer:Eio.Buf_write.t -> limit:int -> on_overflow:(unit -> unit) -> t
end
