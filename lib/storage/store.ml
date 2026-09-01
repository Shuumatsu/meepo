type t = { items : (string, Value.t) Hashtbl.t }
type error = Wrong_type of { key : string; expected : Value_kind.t; actual : Value_kind.t }
type 'a outcome = { result : ('a, error) result; mutated : bool }

let create () = { items = Hashtbl.create 256 }
let present store key = Hashtbl.mem store.items key
let install store key value = Hashtbl.replace store.items key value
let remove store key = Hashtbl.remove store.items key
let unchanged result = { result; mutated = false }
let changed result = { result; mutated = true }

let contents ~expected ~extract store key =
  match Hashtbl.find_opt store.items key with
  | None -> Ok None
  | Some value -> (
      match extract value with
      | Some contents -> Ok (Some contents)
      | None -> Error (Wrong_type { key; expected; actual = Value.kind value }))

let string_contents = contents ~expected:Value_kind.String ~extract:(function Value.String text -> Some text | List _ -> None)
let list_contents = contents ~expected:Value_kind.List ~extract:(function Value.List value -> Some value | String _ -> None)
let get store key = unchanged (string_contents store key)

let set store ~key ~value =
  install store key (Value.String value);
  changed (Ok ())

let delete store key =
  if present store key then (
    remove store key;
    changed (Ok true))
  else unchanged (Ok false)

let push store ~key ~values =
  match list_contents store key with
  | Error error -> unchanged (Error error)
  | Ok (Some value) ->
      List_value.push value values;
      changed (Ok (List_value.length value))
  | Ok None ->
      if values = [] then unchanged (Ok 0)
      else
        let value = List_value.create () in
        List_value.push value values;
        install store key (Value.List value);
        changed (Ok (List_value.length value))

let pop store key =
  match list_contents store key with
  | Error error -> unchanged (Error error)
  | Ok None -> unchanged (Ok None)
  | Ok (Some value) -> (
      match List_value.pop value with
      | None -> unchanged (Ok None)
      | Some element ->
          if List_value.is_empty value then remove store key;
          changed (Ok (Some element)))
