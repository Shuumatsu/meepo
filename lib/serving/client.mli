(** A connection, as seen by the layer that handles its frames. *)

type t

val id : t -> Client_id.t
val peer : t -> Eio.Net.Sockaddr.stream
val sink : t -> Sink.t

val close : t -> unit
(** Idempotent, and callable from any fiber. The connection ends with
    {!Disconnect.Killed} once its read fiber reaches a cancellation point;
    output already appended is still flushed. *)

module Internal : sig
  val create : id:Client_id.t -> peer:Eio.Net.Sockaddr.stream -> sink:Sink.t -> close:(unit -> unit) -> t
end
