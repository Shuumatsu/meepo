type t =
  | Unknown_command of { name : string }
  | Wrong_argument_count of { command : Name.t }
  | Timeout_not_a_float
  | Negative_timeout
  | Unsupported_protocol_version
  | Unsupported_hello_option of { option : string }

let max_reported_length = 64
let render_untrusted bytes = Wire.Error_reply.escape (String.sub bytes 0 (min (String.length bytes) max_reported_length))

let message = function
  | Unknown_command { name } -> Printf.sprintf "unknown command '%s'" (render_untrusted name)
  | Wrong_argument_count { command } -> Printf.sprintf "wrong number of arguments for '%s' command" (Name.canonical command)
  | Timeout_not_a_float -> "timeout is not a float or out of range"
  | Negative_timeout -> "timeout is negative"
  | Unsupported_protocol_version -> "unsupported protocol version"
  | Unsupported_hello_option { option } -> Printf.sprintf "Syntax error in HELLO option '%s'" (render_untrusted option)

let code = function
  | Unsupported_protocol_version -> "NOPROTO"
  | Unknown_command _ | Wrong_argument_count _ | Timeout_not_a_float | Negative_timeout | Unsupported_hello_option _ -> "ERR"

let reply error = { Wire.Error_reply.code = code error; message = message error }
