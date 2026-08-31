type t = Meepo_id_allocator.Id.t

let to_int = Meepo_id_allocator.Id.to_int
let compare = Meepo_id_allocator.Id.compare
let equal = Meepo_id_allocator.Id.equal

module Allocator = struct
  type t = Meepo_id_allocator.t
  type error = Slot_out_of_range of { slot : int; capacity : int }

  (* Connection identifiers only have to be unique and increasing within a process; nothing asks which of two connections
     arrived first by time. Logical timing therefore takes no bits and an allocator never reads the source. The slot field is
     wide enough for one allocator per domain a process may run, and the sequence takes the rest. *)
  let layout =
    match Meepo_id_allocator.Layout.untimed ~slot_bits:8 with
    | Ok layout -> layout
    | Error _ -> invalid_arg "Meepo_serving.Connection.Id.Allocator"

  let capacity = Meepo_id_allocator.Layout.slot_capacity layout

  let create ~slot =
    match Meepo_id_allocator.create ~layout ~slot with
    | Ok allocator -> Ok allocator
    | Error (Meepo_id_allocator.Slot_out_of_range { slot; capacity }) -> Error (Slot_out_of_range { slot; capacity })

  let allocate = Meepo_id_allocator.allocate
end
