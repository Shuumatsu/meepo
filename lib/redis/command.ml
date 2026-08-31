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

let maximum_reported_name = 128
let supported_protocol = 3
let native text = Option.bind (Integer.of_string text) Integer.to_int

let bulk_arguments elements =
  let rec collect elements collected =
    match elements with
    | [] -> Some (List.rev collected)
    | Frame.Bulk_string text :: rest -> collect rest (text :: collected)
    | _ -> None
  in
  collect elements []

let parse_pairs ~name arguments =
  let rec collect arguments collected =
    match arguments with
    | [] -> Ok (Set_many (List.rev collected))
    | key :: value :: rest -> collect rest ((key, value) :: collected)
    | _ -> Error (Wrong_arity name)
  in
  collect arguments []

let parse_timeout text =
  match Decimal.of_string text with
  | None -> Error Invalid_timeout
  | Some seconds -> (
      if seconds < 0. then Error Negative_timeout
      else
        let milliseconds = seconds *. 1000. in
        if milliseconds > Int64.to_float Int64.max_int then Error Invalid_timeout
        else match Int64.of_float milliseconds with 0L -> Ok Forever | milliseconds -> Ok (After_ms milliseconds))

let parse_blocking_pop ~key text =
  match parse_timeout text with Error error -> Error error | Ok timeout -> Ok (Blocking_pop { key; timeout })

let parse_hello text =
  match native text with
  | None -> Error Not_an_integer
  | Some protover when protover = supported_protocol -> Ok (Hello { protover = Some protover })
  | Some protover -> Error (Unsupported_protocol protover)

let dispatch name arguments =
  match (name, arguments) with
  | "get", [ key ] -> Ok (Get key)
  | "get", _ -> Error (Wrong_arity name)
  | "set", [ key; value ] -> Ok (Set { key; value })
  | "set", _ -> Error (Wrong_arity name)
  | "mget", (_ :: _ as keys) -> Ok (Get_many keys)
  | "mget", _ -> Error (Wrong_arity name)
  | "mset", (_ :: _ as pairs) -> parse_pairs ~name pairs
  | "mset", _ -> Error (Wrong_arity name)
  | "del", (_ :: _ as keys) -> Ok (Del keys)
  | "del", _ -> Error (Wrong_arity name)
  | "rpush", key :: (_ :: _ as values) -> Ok (Push { key; values })
  | "rpush", _ -> Error (Wrong_arity name)
  | "lpop", [ key ] -> Ok (Pop key)
  | "lpop", _ -> Error (Wrong_arity name)
  | "blpop", [ key; timeout ] -> parse_blocking_pop ~key timeout
  | "blpop", _ -> Error (Wrong_arity name)
  | "multi", [] -> Ok Multi
  | "exec", [] -> Ok Exec
  | "discard", [] -> Ok Discard
  | ("multi" | "exec" | "discard"), _ -> Error (Wrong_arity name)
  | "ping", [] -> Ok (Ping None)
  | "ping", [ message ] -> Ok (Ping (Some message))
  | "ping", _ -> Error (Wrong_arity name)
  | "hello", [] -> Ok (Hello { protover = None })
  | "hello", [ text ] -> parse_hello text
  | "hello", _ -> Error (Wrong_arity name)
  | _ -> Error (Unknown_command name)

let parse value =
  match value with
  | Frame.Array elements -> (
      match bulk_arguments elements with
      | Some (name :: arguments) -> dispatch (String.lowercase_ascii name) arguments
      | Some [] | None -> Error Malformed_request)
  | _ -> Error Malformed_request

let reported name = if String.length name > maximum_reported_name then String.sub name 0 maximum_reported_name else name

let error_message = function
  | Malformed_request -> "ERR Protocol error: expected an array of bulk strings"
  | Unknown_command name -> "ERR unknown command \'" ^ reported name ^ "\'"
  | Wrong_arity name -> "ERR wrong number of arguments for \'" ^ name ^ "\' command"
  | Not_an_integer -> "ERR value is not an integer or out of range"
  | Invalid_timeout -> "ERR timeout is not a float or out of range"
  | Negative_timeout -> "ERR timeout is negative"
  | Unsupported_protocol _ -> "NOPROTO unsupported protocol version"
