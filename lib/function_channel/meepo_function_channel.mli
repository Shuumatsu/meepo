(** Typed function calls across fibers and domains.

    A submitted callback runs on the receiver. Values captured by callbacks must be immutable, transferred to the receiver, or
    safe for concurrent access. Exactly one fiber should consume a receiver. *)

type sender
type receiver
type create_error = Invalid_capacity of int
type execution_error = Callback_raised of exn
type 'a pending

val create : capacity:int -> (sender * receiver, create_error) result
(** Creates connected endpoints. A capacity of zero provides rendezvous semantics. *)

val submit : sender -> (unit -> 'a) -> 'a pending
(** Enqueues a callback and returns once the receiver accepts it. *)

val await : 'a pending -> ('a, execution_error) result
val call : sender -> (unit -> 'a) -> ('a, execution_error) result

val execute_one : receiver -> unit
(** Takes and executes one callback. *)

val run : receiver -> unit
(** Executes callbacks until the surrounding fiber is cancelled. *)
