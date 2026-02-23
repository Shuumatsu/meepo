type t = Forever | After of { nanoseconds : int }

val parse : string -> (t, Error.t) result
