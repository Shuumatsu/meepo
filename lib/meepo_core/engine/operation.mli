type wrong_type = Wrong_type
type t = Get of string | Set of string * string | Delete of string | Push_back of string * string list | Pop_front of string

type outcome =
  | Got of (string option, wrong_type) result
  | Stored
  | Deleted of bool
  | Pushed of (int, wrong_type) result
  | Popped of (string option, wrong_type) result

val key : t -> string
val only_reads : t -> bool
