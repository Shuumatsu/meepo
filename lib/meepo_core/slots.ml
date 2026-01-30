module Ticket = struct
  type t = { slot : int; generation : int }

  let equal left right = left.slot = right.slot && left.generation = right.generation
  let pp formatter ticket = Format.fprintf formatter "%d@%d" ticket.slot ticket.generation
end

type 'a entry = Occupied of { generation : int; value : 'a } | Vacant of { next_vacant : int option }
type 'a t = { entries : 'a entry Dynarray.t; mutable first_vacant : int option; mutable length : int; mutable insertions : int }

let create () = { entries = Dynarray.create (); first_vacant = None; length = 0; insertions = 0 }
let length slots = slots.length
let is_empty slots = slots.length = 0

let insert_with slots make =
  let generation = slots.insertions in
  let slot, next_vacant =
    match slots.first_vacant with
    | None -> (Dynarray.length slots.entries, None)
    | Some slot -> (
        match Dynarray.get slots.entries slot with
        | Vacant { next_vacant } -> (slot, next_vacant)
        | Occupied _ -> invalid_arg "Slots: the vacancy chain reached an occupied slot")
  in
  let ticket = { Ticket.slot; generation } in
  let entry = Occupied { generation; value = make ticket } in
  if slot = Dynarray.length slots.entries then Dynarray.add_last slots.entries entry else Dynarray.set slots.entries slot entry;
  slots.first_vacant <- next_vacant;
  slots.length <- slots.length + 1;
  slots.insertions <- generation + 1;
  ticket

let find slots (ticket : Ticket.t) =
  if ticket.slot >= Dynarray.length slots.entries then None
  else
    match Dynarray.get slots.entries ticket.slot with
    | Occupied { generation; value } when generation = ticket.generation -> Some value
    | Occupied _ | Vacant _ -> None

let set slots (ticket : Ticket.t) value =
  if Option.is_none (find slots ticket) then invalid_arg "Slots.set: the ticket names no occupied slot";
  Dynarray.set slots.entries ticket.slot (Occupied { generation = ticket.generation; value })

let remove slots (ticket : Ticket.t) =
  let found = find slots ticket in
  if Option.is_some found then begin
    Dynarray.set slots.entries ticket.slot (Vacant { next_vacant = slots.first_vacant });
    slots.first_vacant <- Some ticket.slot;
    slots.length <- slots.length - 1
  end;
  found
