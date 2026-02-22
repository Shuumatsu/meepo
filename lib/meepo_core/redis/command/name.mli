type t =
  | Get
  | Set
  | Get_many
  | Set_many
  | Delete
  | Push_back
  | Pop_front
  | Pop_front_blocking
  | Begin_transaction
  | Commit_transaction
  | Discard_transaction
  | Ping
  | Hello

val all : t list
val canonical : t -> string
val parse : string -> t option
