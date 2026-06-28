type t
type received = Bytes of string | End_of_input | Failed of exn

val start : sw:Eio.Switch.t -> _ Eio.Flow.source -> chunk_size:int -> arrival:Eio.Condition.t -> t
val demand : t -> unit
val take : t -> received option
