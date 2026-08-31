module Id = struct
  type t = int

  let compare = Int.compare
  let equal = Int.equal
  let hash = Hashtbl.hash
  let to_int identifier = identifier
end

type t = {
  mutable logical_timing : int;
  mutable sequence : int;
  slot : int;
  timed : bool;
  sequence_bits : int;
  sequence_mask : int;
  slot_bits : int;
}

type error = Slot_out_of_range of { slot : int; capacity : int }

let create ~layout ~slot =
  let capacity = Layout.slot_capacity layout in
  if slot < 0 || slot >= capacity then Error (Slot_out_of_range { slot; capacity })
  else
    Ok
      {
        logical_timing = 0;
        sequence = 0;
        slot;
        timed = Layout.logical_timing_bits layout > 0;
        sequence_bits = Layout.sequence_bits layout;
        sequence_mask = Layout.sequence_capacity layout - 1;
        slot_bits = Layout.slot_bits layout;
      }

let slot allocator = allocator.slot

(* Shifting the source by the slot field width is what leaves logical timing and the sequence holding its top bits, so they
   cannot overflow before the source does. Without a logical timing field the source has nothing to fill, and the packing then
   returns the sequence unchanged. *)
let allocate allocator =
  if allocator.timed then begin
    let source = Source.now () lsr allocator.slot_bits in
    if source > allocator.logical_timing then begin
      allocator.logical_timing <- source;
      allocator.sequence <- 0
    end
    else if allocator.sequence < allocator.sequence_mask then allocator.sequence <- allocator.sequence + 1
    else begin
      allocator.logical_timing <- allocator.logical_timing + 1;
      allocator.sequence <- 0
    end
  end
  else allocator.sequence <- allocator.sequence + 1;
  (((allocator.logical_timing lsl allocator.sequence_bits) lor allocator.sequence) lsl allocator.slot_bits) lor allocator.slot
