type t =
  | Peer_closed
  | Decode_failed
  | Output_limit_exceeded
  | Killed
  | Server_stopping
  | Transport_error of exn

val to_string : t -> string
