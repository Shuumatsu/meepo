type t =
  | Unknown_command of { name : string }
  | Wrong_argument_count of { command : Name.t }
  | Timeout_not_a_float
  | Negative_timeout
  | Unsupported_protocol_version
  | Unsupported_hello_option of { option : string }

val message : t -> string
val reply : t -> Wire.Error_reply.t
