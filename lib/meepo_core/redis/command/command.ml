module Name = Name
module Error = Error
module Blocking_timeout = Blocking_timeout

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

let total_length = List.fold_left (fun total bytes -> total + String.length bytes) 0

let payload_length = function
  | Get { key } | Pop_front { key } | Pop_front_blocking { key; _ } -> String.length key
  | Set { key; value } -> String.length key + String.length value
  | Get_many { keys } | Delete { keys } -> total_length keys
  | Set_many { pairs } -> List.fold_left (fun total (key, value) -> total + String.length key + String.length value) 0 pairs
  | Push_back { key; elements } -> String.length key + total_length elements
  | Ping { message } -> Option.fold ~none:0 ~some:String.length message
  | Hello -> 0

module Request = struct
  type command = t
  type transaction_control = Begin | Commit | Discard
  type t = Transaction of transaction_control | Command of command

  let rec paired = function
    | [] -> Some []
    | [ _ ] -> None
    | key :: value :: rest -> Option.map (List.cons (key, value)) (paired rest)

  let hello ~version ~options =
    if version <> string_of_int Wire.protocol_version then Error Error.Unsupported_protocol_version
    else match options with [] -> Ok (Command Hello) | option :: _ -> Error (Error.Unsupported_hello_option { option })

  let parse ~name ~arguments =
    match Name.parse name with
    | None -> Error (Error.Unknown_command { name })
    | Some command ->
        begin match (command, arguments) with
        | Name.Begin_transaction, [] -> Ok (Transaction Begin)
        | Name.Commit_transaction, [] -> Ok (Transaction Commit)
        | Name.Discard_transaction, [] -> Ok (Transaction Discard)
        | Name.Get, [ key ] -> Ok (Command (Get { key }))
        | Name.Set, [ key; value ] -> Ok (Command (Set { key; value }))
        | Name.Get_many, (_ :: _ as keys) -> Ok (Command (Get_many { keys }))
        | Name.Set_many, _ :: _ :: _ ->
            Option.fold (paired arguments)
              ~none:(Error (Error.Wrong_argument_count { command }))
              ~some:(fun pairs -> Ok (Command (Set_many { pairs })))
        | Name.Delete, (_ :: _ as keys) -> Ok (Command (Delete { keys }))
        | Name.Push_back, key :: (_ :: _ as elements) -> Ok (Command (Push_back { key; elements }))
        | Name.Pop_front, [ key ] -> Ok (Command (Pop_front { key }))
        | Name.Pop_front_blocking, [ key; timeout ] ->
            Result.map (fun timeout -> Command (Pop_front_blocking { key; timeout })) (Blocking_timeout.parse timeout)
        | Name.Ping, [] -> Ok (Command (Ping { message = None }))
        | Name.Ping, [ message ] -> Ok (Command (Ping { message = Some message }))
        | Name.Hello, [] -> Ok (Command Hello)
        | Name.Hello, version :: options -> hello ~version ~options
        | ( ( Name.Begin_transaction | Name.Commit_transaction | Name.Discard_transaction | Name.Get | Name.Set | Name.Get_many
            | Name.Set_many | Name.Delete | Name.Push_back | Name.Pop_front | Name.Pop_front_blocking | Name.Ping ),
            _ ) ->
            Error (Error.Wrong_argument_count { command })
        end
end
