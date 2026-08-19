type t

val create : unit -> t
val execute_key : t -> now:Time.Instant.t -> 'a Key_request.t -> ('a, Error.t) result * string list
val execute_string : t -> now:Time.Instant.t -> 'a String_request.t -> ('a, Error.t) result * string list
val execute_list : t -> now:Time.Instant.t -> 'a List_request.t -> ('a, Error.t) result * string list
val probe : t -> now:Time.Instant.t -> Blocking.target list -> Blocking.probe
val attempt : t -> now:Time.Instant.t -> Blocking.operation -> (Blocking.attempt, Error.t) result * string list
val next_expiry : t -> Time.Instant.t option
val expire_due : t -> now:Time.Instant.t -> limit:int -> int
