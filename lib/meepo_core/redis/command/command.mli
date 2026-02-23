module Name = Name
module Error = Error

module Blocking_timeout : sig
  type t = Forever | After of { nanoseconds : int }
end

type t =
  | Get of { key : string }
  | Set of { key : string; value : string }
  | Get_many of { keys : string list }
  | Set_many of { pairs : (string * string) list }
  | Delete of { keys : string list }
  | Push_back of { key : string; elements : string list }
  | Pop_front of { key : string }
  | Pop_front_blocking of { key : string; timeout : Blocking_timeout.t }
  | Ping of { message : string option }
  | Hello

val payload_length : t -> int

module Request : sig
  type command := t
  type transaction_control = Begin | Commit | Discard
  type t = Transaction of transaction_control | Command of command

  val parse : name:string -> arguments:string list -> (t, Error.t) result
end
