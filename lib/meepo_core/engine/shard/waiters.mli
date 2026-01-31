module Id : sig
  type t
end

type 'waiter t
type 'waiter handoff = { waiter : 'waiter; element : string }

val create : unit -> 'waiter t
val enqueue : 'waiter t -> string -> 'waiter -> Id.t
val cancel : 'waiter t -> Id.t -> 'waiter option
val hand_off : 'waiter t -> string -> pop:(unit -> string option) -> 'waiter handoff list
val has_waiters : 'waiter t -> bool
