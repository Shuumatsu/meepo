type t = Protocol of Protocol_error.t | Input_limit_exceeded

val message : t -> string
val reply : t -> Error_reply.t
