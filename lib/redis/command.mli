type timeout = Forever | After_ms of int64

type t =
  | Get of string
  | Set of { key : string; value : string }
  | Get_many of string list
  | Set_many of (string * string) list
  | Del of string list
  | Push of { key : string; values : string list }
  | Pop of string
  | Blocking_pop of { key : string; timeout : timeout }
  | Multi
  | Exec
  | Discard
  | Ping of string option
  | Hello of { protover : int option }

type error =
  | Malformed_request
  | Unknown_command of string
  | Wrong_arity of string
  | Not_an_integer
  | Invalid_timeout
  | Negative_timeout
  | Unsupported_protocol of int

val parse : Frame.t -> (t, error) result
val error_message : error -> string
