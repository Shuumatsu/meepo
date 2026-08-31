module List_value = Meepo_storage.List_value

type t = { items : (string, Value.t) Hashtbl.t }

let create () = { items = Hashtbl.create 256 }
let present store key = Hashtbl.mem store.items key
let install store key value = Hashtbl.replace store.items key value
let remove store key = Hashtbl.remove store.items key
let unchanged outcome = (outcome, None)
let changed key outcome = (outcome, Some key)
let wrong_type key expected actual = Error.Wrong_type { key; expected; actual }

let string_contents store key =
  match Hashtbl.find_opt store.items key with
  | None -> Ok None
  | Some (Value.String contents) -> Ok (Some contents)
  | Some (Value.List _) -> Error (wrong_type key Value_kind.String Value_kind.List)

let list_contents store key =
  match Hashtbl.find_opt store.items key with
  | None -> Ok None
  | Some (Value.List value) -> Ok (Some value)
  | Some (Value.String _) -> Error (wrong_type key Value_kind.List Value_kind.String)

let execute_key : type result. t -> result Key_request.t -> (result, Error.t) Stdlib.result * string option =
 fun store request ->
  match request with
  | Key_request.Delete key ->
      if present store key then (
        remove store key;
        changed key (Ok true))
      else unchanged (Ok false)

let execute_string : type result. t -> result String_request.t -> (result, Error.t) Stdlib.result * string option =
 fun store request ->
  match request with
  | String_request.Get key -> unchanged (string_contents store key)
  | Set { key; value } ->
      install store key (Value.String value);
      changed key (Ok ())

let execute_list : type result. t -> result List_request.t -> (result, Error.t) Stdlib.result * string option =
 fun store request ->
  match request with
  | List_request.Push { key; values } -> (
      match list_contents store key with
      | Error error -> unchanged (Error error)
      | Ok (Some value) ->
          List_value.push value values;
          changed key (Ok (List_value.length value))
      | Ok None ->
          if values = [] then unchanged (Ok 0)
          else
            let value = List_value.create () in
            List_value.push value values;
            install store key (Value.List value);
            changed key (Ok (List_value.length value)))
  | Pop key -> (
      match list_contents store key with
      | Error error -> unchanged (Error error)
      | Ok None -> unchanged (Ok None)
      | Ok (Some value) -> (
          match List_value.pop value with
          | None -> unchanged (Ok None)
          | Some element ->
              if List_value.is_empty value then remove store key;
              changed key (Ok (Some element))))
