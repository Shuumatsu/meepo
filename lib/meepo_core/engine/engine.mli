type wrong_type = Operation.wrong_type = Wrong_type

module Unit : sig
  type 'a t

  val get : string -> (string option, wrong_type) result t
  val set : string -> string -> unit t
  val delete : string -> bool t
  val push_back : string -> string list -> (int, wrong_type) result t
  val pop_front : string -> (string option, wrong_type) result t
  val return : 'a -> 'a t
  val map : ('a -> 'b) -> 'a t -> 'b t
  val both : 'a t -> 'b t -> ('a * 'b) t
  val all : 'a t list -> 'a list t
end

type t

val single_core : unit -> t
val submit : t -> 'a Unit.t -> 'a
val is_quiescent : t -> bool
