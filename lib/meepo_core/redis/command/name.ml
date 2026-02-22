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

let canonical = function
  | Get -> "get"
  | Set -> "set"
  | Get_many -> "mget"
  | Set_many -> "mset"
  | Delete -> "del"
  | Push_back -> "rpush"
  | Pop_front -> "lpop"
  | Pop_front_blocking -> "blpop"
  | Begin_transaction -> "multi"
  | Commit_transaction -> "exec"
  | Discard_transaction -> "discard"
  | Ping -> "ping"
  | Hello -> "hello"

let all =
  [
    Get;
    Set;
    Get_many;
    Set_many;
    Delete;
    Push_back;
    Pop_front;
    Pop_front_blocking;
    Begin_transaction;
    Commit_transaction;
    Discard_transaction;
    Ping;
    Hello;
  ]

let is_spelled text name =
  let canonical = canonical name in
  String.length text = String.length canonical && String.lowercase_ascii text = canonical

let parse text = List.find_opt (is_spelled text) all
