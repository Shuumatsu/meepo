type entry = { deadline : Time.Instant.t; key : string; revision : int64 }
type t

val create : unit -> t
val push : t -> entry -> unit
val peek : t -> entry option
val pop : t -> entry option
