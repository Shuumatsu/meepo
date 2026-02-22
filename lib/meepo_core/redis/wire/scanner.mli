type t

val start : t

type outcome = Complete of { frame : Request.t option; length : int } | Incomplete of t

val scan : t -> Unprocessed.t -> (outcome, Protocol_error.t) result
