type t = { mutable data : string array; mutable front : int; mutable length : int }

let initial_capacity = 8

let capacity_for required =
  let rec grow capacity =
    if capacity >= required then capacity else if capacity > Sys.max_array_length / 2 then required else grow (capacity * 2)
  in
  grow initial_capacity

let create () = { data = Array.make initial_capacity ""; front = 0; length = 0 }
let length value = value.length
let is_empty value = value.length = 0

let wrap value index =
  let capacity = Array.length value.data in
  let wrapped = index mod capacity in
  if wrapped < 0 then wrapped + capacity else wrapped

let physical_index value logical_index = wrap value (value.front + logical_index)

let ensure_capacity value required =
  if required > Array.length value.data then (
    let grown = Array.make (capacity_for required) "" in
    for index = 0 to value.length - 1 do
      Array.set grown index (Array.get value.data (physical_index value index))
    done;
    value.data <- grown;
    value.front <- 0)

let push value elements =
  let count = List.length elements in
  if count > 0 then (
    ensure_capacity value (value.length + count);
    List.iteri (fun index element -> Array.set value.data (physical_index value (value.length + index)) element) elements;
    value.length <- value.length + count)

let pop value =
  if is_empty value then None
  else
    let element = Array.get value.data value.front in
    Array.set value.data value.front "";
    value.front <- wrap value (value.front + 1);
    value.length <- value.length - 1;
    if value.length = 0 then value.front <- 0;
    Some element
