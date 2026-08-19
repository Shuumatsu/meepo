type t = { mutable data : string array; mutable front : int; mutable length : int }
type side = Left | Right
type insert_position = Before | After

let initial_capacity = 8

let capacity_for required =
  let rec grow capacity =
    if capacity >= required then capacity else if capacity > Sys.max_array_length / 2 then required else grow (capacity * 2)
  in
  grow initial_capacity

let create () = { data = Array.make initial_capacity ""; front = 0; length = 0 }

let of_list elements =
  let length = List.length elements in
  let data = Array.make (capacity_for length) "" in
  List.iteri (Array.set data) elements;
  { data; front = 0; length }

let length value = value.length
let is_empty value = value.length = 0

let wrap value index =
  let capacity = Array.length value.data in
  let wrapped = index mod capacity in
  if wrapped < 0 then wrapped + capacity else wrapped

let physical_index value logical_index = wrap value (value.front + logical_index)
let get_absolute value index = Array.get value.data (physical_index value index)

let to_list value =
  let elements = ref [] in
  for index = value.length - 1 downto 0 do
    elements := get_absolute value index :: !elements
  done;
  !elements

let ensure_capacity value required =
  if required > Array.length value.data then (
    let grown = Array.make (capacity_for required) "" in
    for index = 0 to value.length - 1 do
      Array.set grown index (get_absolute value index)
    done;
    value.data <- grown;
    value.front <- 0)

let push value side elements =
  let count = List.length elements in
  if count > 0 then (
    ensure_capacity value (value.length + count);
    match side with
    | Left ->
        let new_front = wrap value (value.front - count) in
        List.iteri (fun index element -> Array.set value.data (wrap value (new_front + index)) element) elements;
        value.front <- new_front;
        value.length <- value.length + count
    | Right ->
        List.iteri (fun index element -> Array.set value.data (physical_index value (value.length + index)) element) elements;
        value.length <- value.length + count)

let pop value side =
  if is_empty value then None
  else
    let index = match side with Left -> value.front | Right -> physical_index value (value.length - 1) in
    let element = Array.get value.data index in
    Array.set value.data index "";
    (match side with Left -> value.front <- wrap value (value.front + 1) | Right -> ());
    value.length <- value.length - 1;
    if value.length = 0 then value.front <- 0;
    Some element

let get value index = Option.map (get_absolute value) (Index_range.index index ~length:value.length)

let set value index element =
  match Index_range.index index ~length:value.length with
  | None -> false
  | Some absolute ->
      Array.set value.data (physical_index value absolute) element;
      true

let range value ~start ~stop =
  match Index_range.normalize ~start ~stop ~length:value.length with
  | None -> []
  | Some (first, last) ->
      let elements = ref [] in
      for index = last downto first do
        elements := get_absolute value index :: !elements
      done;
      !elements

let replace value elements =
  let replacement = of_list elements in
  value.data <- replacement.data;
  value.front <- replacement.front;
  value.length <- replacement.length

let remove_from_left elements ~element ~limit =
  let rec loop remaining removed kept =
    match remaining with
    | [] -> (removed, List.rev kept)
    | current :: rest when current = element && removed < limit -> loop rest (removed + 1) kept
    | current :: rest -> loop rest removed (current :: kept)
  in
  loop elements 0 []

let remove value ~element ~count =
  let from_right = count < 0 in
  let limit = if count = 0 then max_int else if count = min_int then max_int else abs count in
  let elements = to_list value in
  let removed, kept =
    if from_right then
      let removed, reversed = remove_from_left (List.rev elements) ~element ~limit in
      (removed, List.rev reversed)
    else remove_from_left elements ~element ~limit
  in
  replace value kept;
  removed

let insert value ~position ~pivot ~element =
  let rec add prefix remaining =
    match remaining with
    | [] -> None
    | current :: rest when current = pivot ->
        let inserted = match position with Before -> element :: current :: rest | After -> current :: element :: rest in
        Some (List.rev_append prefix inserted)
    | current :: rest -> add (current :: prefix) rest
  in
  match add [] (to_list value) with
  | None -> false
  | Some elements ->
      replace value elements;
      true

let trim value ~start ~stop = replace value (range value ~start ~stop)

let clear value =
  Array.fill value.data 0 (Array.length value.data) "";
  value.front <- 0;
  value.length <- 0
