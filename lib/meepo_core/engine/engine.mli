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

module Handle : sig
  type 'a t

  val poll : 'a t -> 'a option
  val is_waiter : 'a t -> bool
  val cancel_wait : 'a t -> unit
  val abandon : 'a t -> unit
end

type t
type 'a submitted = Ready of 'a | Pending of 'a Handle.t

val single_core : unit -> t
val submit : t -> wake:(unit -> unit) -> 'a Unit.t -> 'a submitted
val pop_front_or_wait : t -> wake:(unit -> unit) -> string -> (string option, wrong_type) result submitted
val is_quiescent : t -> bool
