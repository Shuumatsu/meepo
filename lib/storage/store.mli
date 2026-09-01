(** The keyspace of one shard. *)

type t

type error =
  | Wrong_type of { key : string; expected : Value_kind.t; actual : Value_kind.t }
      (** A key holds a value of a kind the operation cannot work with. *)

type 'a outcome = { result : ('a, error) result; mutated : bool }

val create : unit -> t
val present : t -> string -> bool
val get : t -> string -> string option outcome
val set : t -> key:string -> value:string -> unit outcome
val delete : t -> string -> bool outcome
val push : t -> key:string -> values:string list -> int outcome
val pop : t -> string -> string option outcome
