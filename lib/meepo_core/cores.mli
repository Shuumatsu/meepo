module Core_id : sig
  type t

  val of_int : int -> t
  val to_int : t -> int
  val equal : t -> t -> bool
  val pp : Format.formatter -> t -> unit
end

type 'message mailbox = { core : Core_id.t; cores : int; send : Core_id.t -> 'message -> unit }
