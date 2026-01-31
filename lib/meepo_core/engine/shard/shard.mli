module Waiter_id = Waiters.Id

type 'waiter t
type 'waiter handoff = 'waiter Waiters.handoff = { waiter : 'waiter; element : string }

val create : unit -> 'waiter t
val run : 'waiter t -> Operation.t list -> Operation.outcome list * 'waiter handoff list
val pop_front : 'waiter t -> string -> (string option, Operation.wrong_type) result
val wait : 'waiter t -> string -> 'waiter -> Waiter_id.t
val cancel : 'waiter t -> Waiter_id.t -> 'waiter option
val has_waiters : 'waiter t -> bool
