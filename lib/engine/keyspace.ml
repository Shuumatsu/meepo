module String_value = Meepo_storage.String_value
module List_value = Meepo_storage.List_value

type item = { mutable value : Value.t; mutable deadline : Time.Instant.t option; mutable revision : int64 }

type reservation = {
  operation : Operation_id.t;
  key : string;
  side : List_request.side;
  element : string;
  deadline : Time.Instant.t option;
}

module Reservation_table = Hashtbl.Make (struct
  type t = Operation_id.t

  let equal = Operation_id.equal
  let hash id = Int64.hash (Operation_id.to_int64 id)
end)

type t = {
  items : (string, item) Hashtbl.t;
  expirations : Expiry_index.t;
  reservations : reservation Reservation_table.t;
  reserved_keys : (string, Operation_id.t) Hashtbl.t;
  mutable next_revision : int64;
}

let create () =
  {
    items = Hashtbl.create 256;
    expirations = Expiry_index.create ();
    reservations = Reservation_table.create 16;
    reserved_keys = Hashtbl.create 16;
    next_revision = 0L;
  }

let fresh_revision keyspace =
  let revision = keyspace.next_revision in
  keyspace.next_revision <- Int64.succ revision;
  revision

let deadline_equal left right =
  match (left, right) with
  | None, None -> true
  | Some left, Some right -> Time.Instant.compare left right = 0
  | None, Some _ | Some _, None -> false

let expired ~now = function None -> false | Some deadline -> Time.Instant.compare deadline now <= 0
let remove keyspace key = Hashtbl.remove keyspace.items key

let find_item keyspace ~now key =
  match Hashtbl.find_opt keyspace.items key with
  | Some item when expired ~now item.deadline ->
      remove keyspace key;
      None
  | item -> item

let index_deadline keyspace key (item : item) =
  match item.deadline with
  | None -> ()
  | Some deadline -> Expiry_index.push keyspace.expirations { deadline; key; revision = item.revision }

let install keyspace key value deadline =
  let item = { value; deadline; revision = fresh_revision keyspace } in
  Hashtbl.replace keyspace.items key item;
  index_deadline keyspace key item

let update_deadline keyspace key (item : item) deadline =
  item.deadline <- deadline;
  item.revision <- fresh_revision keyspace;
  index_deadline keyspace key item

let kind (item : item) = Value.kind item.value
let wrong_type key expected (item : item) = Error.Wrong_type { key; expected; actual = kind item }

let string_item keyspace ~now key =
  match find_item keyspace ~now key with
  | None -> Ok None
  | Some ({ value = Value.String value; _ } as item) -> Ok (Some (item, value))
  | Some item -> Error (wrong_type key Value_kind.String item)

let list_item keyspace ~now key =
  match find_item keyspace ~now key with
  | None -> Ok None
  | Some ({ value = Value.List value; _ } as item) -> Ok (Some (item, value))
  | Some item -> Error (wrong_type key Value_kind.List item)

let prune_list keyspace key value = if List_value.is_empty value then remove keyspace key

let map_string_error = function
  | String_value.Negative_offset -> Error.Negative_offset
  | Offset_out_of_range -> Offset_out_of_range
  | Invalid_bit bit -> Invalid_bit bit
  | Invalid_bit_operation -> Invalid_bit_operation
  | Not_an_integer -> Not_an_integer
  | Integer_overflow -> Integer_overflow
  | Not_a_float -> Not_a_float

let unchanged outcome = (outcome, [])
let changed key outcome = (outcome, [ key ])

let execute_key : type result. t -> now:Time.Instant.t -> result Key_request.t -> (result, Error.t) Stdlib.result * string list
    =
 fun keyspace ~now request ->
  match request with
  | Key_request.Exists key -> unchanged (Ok (Option.is_some (find_item keyspace ~now key)))
  | Kind key ->
      let result = Option.map kind (find_item keyspace ~now key) in
      unchanged (Ok result)
  | Delete key ->
      let existed = Option.is_some (find_item keyspace ~now key) in
      if existed then (
        remove keyspace key;
        changed key (Ok true))
      else unchanged (Ok false)
  | Expire_at { key; deadline } -> (
      match find_item keyspace ~now key with
      | None -> unchanged (Ok false)
      | Some item ->
          if Time.Instant.compare deadline now <= 0 then remove keyspace key
          else update_deadline keyspace key item (Some deadline);
          changed key (Ok true))
  | Persist key -> (
      match find_item keyspace ~now key with
      | None -> unchanged (Ok false)
      | Some { deadline = None; _ } -> unchanged (Ok false)
      | Some item ->
          update_deadline keyspace key item None;
          changed key (Ok true))
  | Ttl key -> (
      match find_item keyspace ~now key with
      | None -> unchanged (Ok Expiry.Missing)
      | Some { deadline = None; _ } -> unchanged (Ok Expiry.Persistent)
      | Some { deadline = Some deadline; _ } -> (
          match Time.Instant.remaining ~now ~deadline with
          | None ->
              remove keyspace key;
              unchanged (Ok Expiry.Missing)
          | Some span -> unchanged (Ok (Expiry.Expires_in span))))

let set_deadline_from_policy (previous : item option) = function
  | Expiry.Preserve -> Option.bind previous (fun item -> item.deadline)
  | Persistent -> None
  | Expires_at deadline -> Some deadline

let apply_set keyspace ~now ~key ~value ~condition ~expiry =
  let previous = find_item keyspace ~now key in
  let should_apply =
    match condition with
    | String_request.Always -> true
    | If_absent -> Option.is_none previous
    | If_present -> Option.is_some previous
  in
  if not should_apply then unchanged (Ok String_request.Skipped)
  else
    let deadline = set_deadline_from_policy previous expiry in
    if expired ~now deadline then remove keyspace key
    else install keyspace key (Value.String (String_value.create value)) deadline;
    changed key (Ok String_request.Applied)

let with_string_for_write keyspace ~now ~key ~initial operation =
  match string_item keyspace ~now key with
  | Error error -> unchanged (Error error)
  | Ok (Some (_, value)) -> (
      match operation value with
      | Error error -> unchanged (Error (map_string_error error))
      | Ok result -> changed key (Ok result))
  | Ok None -> (
      let value = String_value.create initial in
      match operation value with
      | Error error -> unchanged (Error (map_string_error error))
      | Ok result ->
          install keyspace key (Value.String value) None;
          changed key (Ok result))

let execute_string : type result.
    t -> now:Time.Instant.t -> result String_request.t -> (result, Error.t) Stdlib.result * string list =
 fun keyspace ~now request ->
  match request with
  | String_request.Get key -> (
      match string_item keyspace ~now key with
      | Error error -> unchanged (Error error)
      | Ok None -> unchanged (Ok None)
      | Ok (Some (_, value)) -> unchanged (Ok (Some (String_value.to_string value))))
  | Set { key; value; condition; expiry } -> apply_set keyspace ~now ~key ~value ~condition ~expiry
  | Length key -> (
      match string_item keyspace ~now key with
      | Error error -> unchanged (Error error)
      | Ok None -> unchanged (Ok 0)
      | Ok (Some (_, value)) -> unchanged (Ok (String_value.length value)))
  | Append { key; suffix } ->
      with_string_for_write keyspace ~now ~key ~initial:"" (fun value -> Ok (String_value.append value suffix))
  | Range { key; start; stop } -> (
      match string_item keyspace ~now key with
      | Error error -> unchanged (Error error)
      | Ok None -> unchanged (Ok "")
      | Ok (Some (_, value)) -> unchanged (Ok (String_value.range value ~start ~stop)))
  | Set_range { key; offset; value = replacement } ->
      with_string_for_write keyspace ~now ~key ~initial:"" (fun value -> String_value.set_range value ~offset replacement)
  | Get_bit { key; offset } -> (
      match string_item keyspace ~now key with
      | Error error -> unchanged (Error error)
      | Ok item ->
          let value = match item with None -> String_value.empty () | Some (_, value) -> value in
          let result = String_value.get_bit value ~offset |> Result.map_error map_string_error in
          unchanged result)
  | Set_bit { key; offset; bit } ->
      with_string_for_write keyspace ~now ~key ~initial:"" (fun value -> String_value.set_bit value ~offset ~bit)
  | Bit_count { key; range } -> (
      match string_item keyspace ~now key with
      | Error error -> unchanged (Error error)
      | Ok None -> unchanged (Ok 0)
      | Ok (Some (_, value)) -> unchanged (Ok (String_value.bit_count ?range value)))
  | Bit_pos { key; bit; range } -> (
      match string_item keyspace ~now key with
      | Error error -> unchanged (Error error)
      | Ok item ->
          let value = match item with None -> String_value.empty () | Some (_, value) -> value in
          let result = String_value.bit_pos value ~bit ?range () |> Result.map_error map_string_error in
          unchanged result)
  | Incr_by { key; increment } ->
      with_string_for_write keyspace ~now ~key ~initial:"0" (fun value -> String_value.incr_by value increment)
  | Incr_by_float { key; increment } ->
      with_string_for_write keyspace ~now ~key ~initial:"0" (fun value -> String_value.incr_by_float value increment)

let inspect_list keyspace ~now key =
  match find_item keyspace ~now key with
  | None -> List_request.Missing
  | Some { value = Value.List value; _ } -> List_request.Present { length = List_value.length value }
  | Some item -> List_request.Other (kind item)

let push_list keyspace ~now ~key ~side ~values ~mode =
  match list_item keyspace ~now key with
  | Error error -> unchanged (Error error)
  | Ok None ->
      if mode = List_request.Only_if_exists || values = [] then unchanged (Ok 0)
      else
        let value = List_value.create () in
        List_value.push value side values;
        install keyspace key (Value.List value) None;
        changed key (Ok (List_value.length value))
  | Ok (Some (_, value)) ->
      if values = [] then unchanged (Ok (List_value.length value))
      else (
        List_value.push value side values;
        changed key (Ok (List_value.length value)))

let pop_list keyspace ~now ~key ~side =
  match list_item keyspace ~now key with
  | Error error -> unchanged (Error error)
  | Ok None -> unchanged (Ok None)
  | Ok (Some (_, value)) -> (
      match List_value.pop value side with
      | None -> unchanged (Ok None)
      | Some element ->
          prune_list keyspace key value;
          changed key (Ok (Some element)))

let move_local keyspace ~now ~source ~destination ~pop_side ~push_side =
  match list_item keyspace ~now source with
  | Error error -> unchanged (Error error)
  | Ok None -> unchanged (Ok None)
  | Ok (Some (_, source_value)) -> (
      if String.equal source destination then (
        match List_value.pop source_value pop_side with
        | None -> unchanged (Ok None)
        | Some element ->
            List_value.push source_value push_side [ element ];
            changed source (Ok (Some element)))
      else
        match list_item keyspace ~now destination with
        | Error error -> unchanged (Error error)
        | Ok destination_item -> (
            match List_value.pop source_value pop_side with
            | None -> unchanged (Ok None)
            | Some element ->
                prune_list keyspace source source_value;
                let destination_value =
                  match destination_item with
                  | Some (_, value) -> value
                  | None ->
                      let value = List_value.create () in
                      install keyspace destination (Value.List value) None;
                      value
                in
                List_value.push destination_value push_side [ element ];
                (Ok (Some element), [ source; destination ])))

let matching_reservation reservation key side = String.equal reservation.key key && reservation.side = side

let release_reservation keyspace reservation =
  Reservation_table.remove keyspace.reservations reservation.operation;
  match Hashtbl.find_opt keyspace.reserved_keys reservation.key with
  | Some operation when Operation_id.equal operation reservation.operation ->
      Hashtbl.remove keyspace.reserved_keys reservation.key
  | Some _ | None -> ()

let reserve_pop keyspace ~now ~operation ~key ~side =
  match Reservation_table.find_opt keyspace.reservations operation with
  | Some reservation ->
      if matching_reservation reservation key side then unchanged (Ok (List_request.Already_reserved reservation.element))
      else unchanged (Ok List_request.Reservation_conflict)
  | None when Option.is_some (Hashtbl.find_opt keyspace.reserved_keys key) -> unchanged (Ok List_request.Reservation_conflict)
  | None -> (
      match list_item keyspace ~now key with
      | Error error -> unchanged (Error error)
      | Ok None -> unchanged (Ok List_request.Source_empty)
      | Ok (Some (item, value)) -> (
          match List_value.pop value side with
          | None -> unchanged (Ok List_request.Source_empty)
          | Some element ->
              Reservation_table.add keyspace.reservations operation { operation; key; side; element; deadline = item.deadline };
              Hashtbl.add keyspace.reserved_keys key operation;
              prune_list keyspace key value;
              changed key (Ok (List_request.Reserved element))))

let commit_pop keyspace ~operation ~key =
  match Reservation_table.find_opt keyspace.reservations operation with
  | None -> unchanged (Ok List_request.Reservation_missing)
  | Some reservation when not (String.equal reservation.key key) -> unchanged (Ok List_request.Resolution_conflict)
  | Some reservation ->
      release_reservation keyspace reservation;
      unchanged (Ok List_request.Resolved)

let rollback_pop keyspace ~now ~operation ~key =
  match Reservation_table.find_opt keyspace.reservations operation with
  | None -> unchanged (Ok List_request.Reservation_missing)
  | Some reservation when not (String.equal reservation.key key) -> unchanged (Ok List_request.Resolution_conflict)
  | Some reservation -> (
      let current = find_item keyspace ~now key in
      if expired ~now reservation.deadline then
        let () = release_reservation keyspace reservation in
        unchanged (Ok List_request.Resolved)
      else
        match current with
        | None ->
            let value = List_value.create () in
            List_value.push value reservation.side [ reservation.element ];
            install keyspace key (Value.List value) reservation.deadline;
            release_reservation keyspace reservation;
            changed key (Ok List_request.Resolved)
        | Some ({ value = Value.List value; _ } as item) when deadline_equal item.deadline reservation.deadline ->
            List_value.push value reservation.side [ reservation.element ];
            release_reservation keyspace reservation;
            changed key (Ok List_request.Resolved)
        | Some _ -> unchanged (Ok List_request.Resolution_conflict))

let execute_list : type result.
    t -> now:Time.Instant.t -> result List_request.t -> (result, Error.t) Stdlib.result * string list =
 fun keyspace ~now request ->
  match request with
  | List_request.Inspect key -> unchanged (Ok (inspect_list keyspace ~now key))
  | Push { key; side; values; mode } -> push_list keyspace ~now ~key ~side ~values ~mode
  | Pop { key; side } -> pop_list keyspace ~now ~key ~side
  | Length key -> (
      match list_item keyspace ~now key with
      | Error error -> unchanged (Error error)
      | Ok None -> unchanged (Ok 0)
      | Ok (Some (_, value)) -> unchanged (Ok (List_value.length value)))
  | Index { key; index } -> (
      match list_item keyspace ~now key with
      | Error error -> unchanged (Error error)
      | Ok None -> unchanged (Ok None)
      | Ok (Some (_, value)) -> unchanged (Ok (List_value.get value index)))
  | Range { key; start; stop } -> (
      match list_item keyspace ~now key with
      | Error error -> unchanged (Error error)
      | Ok None -> unchanged (Ok [])
      | Ok (Some (_, value)) -> unchanged (Ok (List_value.range value ~start ~stop)))
  | Set { key; index; value = element } -> (
      match list_item keyspace ~now key with
      | Error error -> unchanged (Error error)
      | Ok None -> unchanged (Error (Error.Missing_key key))
      | Ok (Some (_, value)) ->
          if List_value.set value index element then changed key (Ok ())
          else unchanged (Error (Error.Index_out_of_range { key; index })))
  | Insert { key; position; pivot; value = element } -> (
      match list_item keyspace ~now key with
      | Error error -> unchanged (Error error)
      | Ok None -> unchanged (Ok List_request.Key_missing)
      | Ok (Some (_, value)) ->
          if List_value.insert value ~position ~pivot ~element then
            changed key (Ok (List_request.Inserted (List_value.length value)))
          else unchanged (Ok List_request.Pivot_missing))
  | Remove { key; value = element; count } -> (
      match list_item keyspace ~now key with
      | Error error -> unchanged (Error error)
      | Ok None -> unchanged (Ok 0)
      | Ok (Some (_, value)) ->
          let removed = List_value.remove value ~element ~count in
          if removed = 0 then unchanged (Ok 0)
          else (
            prune_list keyspace key value;
            changed key (Ok removed)))
  | Trim { key; start; stop } -> (
      match list_item keyspace ~now key with
      | Error error -> unchanged (Error error)
      | Ok None -> unchanged (Ok ())
      | Ok (Some (_, value)) ->
          List_value.trim value ~start ~stop;
          prune_list keyspace key value;
          changed key (Ok ()))
  | Move_local { source; destination; pop_side; push_side } ->
      move_local keyspace ~now ~source ~destination ~pop_side ~push_side
  | Reserve_pop { operation; key; side } -> reserve_pop keyspace ~now ~operation ~key ~side
  | Commit_pop { operation; key } -> commit_pop keyspace ~operation ~key
  | Rollback_pop { operation; key } -> rollback_pop keyspace ~now ~operation ~key

let probe keyspace ~now targets =
  targets
  |> List.map (fun target ->
      let key = Blocking.key target in
      match find_item keyspace ~now key with
      | None -> Blocking.Blocked
      | Some { value = Value.List _; _ } -> Blocking.Available target
      | Some item -> Blocking.Invalid_type { target; actual = kind item })
  |> Blocking.earliest

let attempt_pop keyspace ~now keys side =
  let rec attempt = function
    | [] -> unchanged (Ok Blocking.Would_block)
    | key :: rest -> (
        match pop_list keyspace ~now ~key ~side with
        | Error error, _ -> unchanged (Error error)
        | Ok None, _ -> attempt rest
        | Ok (Some value), changed_keys -> (Ok (Blocking.Completed (Blocking.Popped { key; value })), changed_keys))
  in
  attempt keys

let attempt keyspace ~now operation =
  match operation with
  | Blocking.Pop { keys; side } -> attempt_pop keyspace ~now keys side
  | Move { source; destination; pop_side; push_side } -> (
      match move_local keyspace ~now ~source ~destination ~pop_side ~push_side with
      | Error error, _ -> unchanged (Error error)
      | Ok None, _ -> unchanged (Ok Blocking.Would_block)
      | Ok (Some value), changed_keys -> (Ok (Blocking.Completed (Blocking.Moved value)), changed_keys))

let valid_expiry keyspace entry =
  match Hashtbl.find_opt keyspace.items entry.Expiry_index.key with
  | Some item when Int64.equal item.revision entry.revision && deadline_equal item.deadline (Some entry.deadline) -> true
  | Some _ | None -> false

let rec next_expiry keyspace =
  match Expiry_index.peek keyspace.expirations with
  | None -> None
  | Some entry when valid_expiry keyspace entry -> Some entry.deadline
  | Some _ ->
      ignore (Expiry_index.pop keyspace.expirations);
      next_expiry keyspace

let expire_due keyspace ~now ~limit =
  let expired_count = ref 0 in
  let continue = ref (limit > 0) in
  while !continue do
    match Expiry_index.peek keyspace.expirations with
    | None -> continue := false
    | Some entry when not (valid_expiry keyspace entry) -> ignore (Expiry_index.pop keyspace.expirations)
    | Some entry when Time.Instant.compare entry.deadline now <= 0 ->
        ignore (Expiry_index.pop keyspace.expirations);
        remove keyspace entry.key;
        incr expired_count;
        if !expired_count >= limit then continue := false
    | Some _ -> continue := false
  done;
  !expired_count
