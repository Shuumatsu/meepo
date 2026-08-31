type t =
  | Peer_closed
  | Decode_failed
  | Output_limit_exceeded
  | Killed
  | Server_stopping
  | Transport_error of exn

let to_string reason =
  match reason with
  | Peer_closed -> "peer closed"
  | Decode_failed -> "decode failed"
  | Output_limit_exceeded -> "output limit exceeded"
  | Killed -> "killed"
  | Server_stopping -> "server stopping"
  | Transport_error exn -> "transport error: " ^ Printexc.to_string exn
