module Id = struct
  type t = int

  let compare = Int.compare
  let equal = Int.equal
  let hash = Hashtbl.hash
  let to_int identifier = identifier
  let core_id ~layout identifier = identifier land (Layout.core_capacity layout - 1)
  let sequence ~layout identifier = (identifier lsr Layout.core_bits layout) land (Layout.sequence_capacity layout - 1)
  let logical_timing ~layout identifier = identifier lsr (Layout.core_bits layout + Layout.sequence_bits layout)
end

type t = {
  mutable logical_timing : int;
  mutable sequence : int;
  core_id : int;
  timed : bool;
  sequence_bits : int;
  sequence_mask : int;
  core_bits : int;
}

type error = Core_id_out_of_range of { core_id : int; capacity : int }

(* Logical timing and the sequence hold every bit of an identifier above its core id, so together they hold the top bits of the
   source and cannot overflow before the source itself does. That also makes the core field width the shift taking the source to
   a logical timing unit. *)
let create ~layout ~core_id =
  let capacity = Layout.core_capacity layout in
  if core_id < 0 || core_id >= capacity then Error (Core_id_out_of_range { core_id; capacity })
  else
    Ok
      {
        logical_timing = 0;
        sequence = 0;
        core_id;
        timed = Layout.logical_timing_bits layout > 0;
        sequence_bits = Layout.sequence_bits layout;
        sequence_mask = Layout.sequence_capacity layout - 1;
        core_bits = Layout.core_bits layout;
      }

let core_id allocator = allocator.core_id

(* Logical timing and the sequence hold every bit of an identifier above its core id, so together they hold the top bits of the
   source and cannot overflow before the source itself does. That is also why the core field width is the shift taking the source
   to a logical timing unit.

   Without a logical timing field there is nothing for the source to fill, so it is not read and logical timing stays zero, which
   leaves the packing below returning the sequence unchanged. *)
let allocate allocator =
  if allocator.timed then begin
    let source = Source.now () lsr allocator.core_bits in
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
  (((allocator.logical_timing lsl allocator.sequence_bits) lor allocator.sequence) lsl allocator.core_bits)
  lor allocator.core_id
