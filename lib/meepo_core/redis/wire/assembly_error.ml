type t = Protocol of Protocol_error.t | Input_limit_exceeded

let message = function
  | Protocol error -> Protocol_error.message error
  | Input_limit_exceeded -> "request exceeds the input buffer limit"

let reply error = { Error_reply.code = "ERR"; message = message error }
