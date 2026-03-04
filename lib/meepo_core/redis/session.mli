module Limits : sig
  type t = { commands : int; bytes : int }

  val default : t
end

module Error : sig
  type t = Not_in_transaction of { command : string } | Nested | Aborted | Queue_full

  val reply : t -> Wire.Error_reply.t
end

type t
type enqueued = No_transaction | Queued of t | Rejected of Error.t

val create : client_id:int -> Limits.t -> t
val client_id : t -> int
val multi : t -> (t, Error.t) result
val exec : t -> t * (Command.t list, Error.t) result
val discard : t -> t * (unit, Error.t) result
val enqueue : t -> Command.t -> enqueued
val command_rejected : t -> t
