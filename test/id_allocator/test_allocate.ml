module Id = Meepo_id_allocator.Id
module Layout = Meepo_id_allocator.Layout

let layout_exn ~sequence_bits ~slot_bits =
  match Layout.create ~sequence_bits ~slot_bits with Ok layout -> layout | Error _ -> assert false

let slot_of ~layout id = Id.to_int id land (Layout.slot_capacity layout - 1)
let sequence_of ~layout id = (Id.to_int id lsr Layout.slot_bits layout) land (Layout.sequence_capacity layout - 1)
let logical_timing_of ~layout id = Id.to_int id lsr (Layout.slot_bits layout + Layout.sequence_bits layout)

let allocator_exn ~layout ~slot =
  match Meepo_id_allocator.create ~layout ~slot with Ok allocator -> allocator | Error _ -> assert false

(* Strictly increasing, and the packed value is exactly the triple its fields decode to. *)
let () =
  let layout = Layout.default in
  let allocator = allocator_exn ~layout ~slot:3 in
  let previous = ref (-1) in
  for _ = 1 to 200_000 do
    let id = Meepo_id_allocator.allocate allocator in
    assert (Id.to_int id > !previous);
    assert (slot_of ~layout id = 3);
    assert (sequence_of ~layout id < Layout.sequence_capacity layout);
    assert (Id.to_int id = (((logical_timing_of ~layout id lsl 4) lor sequence_of ~layout id) lsl 4) lor 3);
    previous := Id.to_int id
  done

let () =
  let layout = layout_exn ~sequence_bits:6 ~slot_bits:2 in
  assert (Meepo_id_allocator.create ~layout ~slot:4 = Error (Slot_out_of_range { slot = 4; capacity = 4 }));
  assert (Meepo_id_allocator.create ~layout ~slot:(-1) = Error (Slot_out_of_range { slot = -1; capacity = 4 }));
  assert (Meepo_id_allocator.slot (allocator_exn ~layout ~slot:3) = 3)

(* Allocators of one space share nothing, so their identifiers cannot collide however they interleave. *)
let () =
  let layout = Layout.default in
  let first = allocator_exn ~layout ~slot:0 and second = allocator_exn ~layout ~slot:1 in
  let seen = Hashtbl.create 8192 in
  for _ = 1 to 2_000 do
    List.iter
      (fun allocator ->
        let id = Id.to_int (Meepo_id_allocator.allocate allocator) in
        assert (not (Hashtbl.mem seen id));
        Hashtbl.add seen id ())
      [ first; second; second; first ]
  done

(* With no sequence field every allocation landing on one source unit advances logical timing instead. *)
let () =
  let layout = layout_exn ~sequence_bits:0 ~slot_bits:4 in
  let allocator = allocator_exn ~layout ~slot:5 in
  let previous = ref (-1) in
  for _ = 1 to 20_000 do
    let id = Meepo_id_allocator.allocate allocator in
    assert (sequence_of ~layout id = 0);
    assert (slot_of ~layout id = 5);
    assert (Id.to_int id > !previous);
    previous := Id.to_int id
  done

(* A space with a single allocator needs neither the sequence nor the slot field. *)
let () =
  let layout = layout_exn ~sequence_bits:0 ~slot_bits:0 in
  let allocator = allocator_exn ~layout ~slot:0 in
  assert (Meepo_id_allocator.create ~layout ~slot:1 = Error (Slot_out_of_range { slot = 1; capacity = 1 }));
  let first = Meepo_id_allocator.allocate allocator in
  let second = Meepo_id_allocator.allocate allocator in
  assert (Id.compare first second < 0);
  assert (slot_of ~layout first = 0 && sequence_of ~layout first = 0)

(* A wide slot field coarsens the source unit enough that every allocation here lands on one of them, which a sequence field of
   two entries cannot absorb, so the carry path runs constantly. *)
let () =
  let layout = layout_exn ~sequence_bits:1 ~slot_bits:24 in
  let capacity = Layout.sequence_capacity layout in
  let allocator = allocator_exn ~layout ~slot:0 in
  let seen = Hashtbl.create 65_536 in
  let previous = ref (-1) in
  let timing = ref (-1) in
  let per_timing = ref 0 in
  let carried = ref false in
  for _ = 1 to 30_000 do
    let id = Meepo_id_allocator.allocate allocator in
    let key = Id.to_int id in
    assert (not (Hashtbl.mem seen key));
    Hashtbl.add seen key ();
    assert (key > !previous);
    previous := key;
    let current = logical_timing_of ~layout id in
    assert (current >= !timing);
    assert (sequence_of ~layout id < capacity);
    if current = !timing then incr per_timing
    else begin
      if !timing >= 0 && current = !timing + 1 then carried := true;
      timing := current;
      per_timing := 1
    end;
    assert (!per_timing <= capacity)
  done;
  assert !carried

(* Without a logical timing field the source is never read and the sequence is the whole identifier above the slot. *)
let () =
  let layout = layout_exn ~sequence_bits:58 ~slot_bits:4 in
  let first = allocator_exn ~layout ~slot:0 and second = allocator_exn ~layout ~slot:9 in
  let seen = Hashtbl.create 262_144 in
  let previous = Array.make 16 (-1) in
  for step = 1 to 50_000 do
    List.iter
      (fun allocator ->
        let id = Meepo_id_allocator.allocate allocator in
        let slot = Meepo_id_allocator.slot allocator in
        assert (logical_timing_of ~layout id = 0);
        assert (sequence_of ~layout id = step);
        assert (slot_of ~layout id = slot);
        assert (Id.to_int id > previous.(slot));
        previous.(slot) <- Id.to_int id;
        let key = Id.to_int id in
        assert (not (Hashtbl.mem seen key));
        Hashtbl.add seen key ())
      [ first; second ]
  done;
  assert (Hashtbl.length seen = 100_000)
