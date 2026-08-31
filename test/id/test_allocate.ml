module Id = Meepo_id.Id
module Layout = Meepo_id.Layout

let layout_exn ~logical_timing_bits ~sequence_bits ~core_bits =
  match Layout.create ~logical_timing_bits ~sequence_bits ~core_bits with Ok layout -> layout | Error _ -> assert false

let allocator_exn ~layout ~core_id =
  match Meepo_id.create ~layout ~core_id with Ok allocator -> allocator | Error _ -> assert false

(* Strictly increasing, and the packed value is exactly the triple its fields decode to. *)
let () =
  let layout = Layout.default in
  let allocator = allocator_exn ~layout ~core_id:3 in
  let previous = ref (-1) in
  for _ = 1 to 200_000 do
    let id = Meepo_id.allocate allocator in
    assert (Id.to_int id > !previous);
    assert (Id.core_id ~layout id = 3);
    assert (Id.sequence ~layout id < Layout.sequence_capacity layout);
    assert (Id.to_int id = (((Id.logical_timing ~layout id lsl 4) lor Id.sequence ~layout id) lsl 4) lor 3);
    previous := Id.to_int id
  done

let () =
  let layout = layout_exn ~logical_timing_bits:54 ~sequence_bits:6 ~core_bits:2 in
  assert (Meepo_id.create ~layout ~core_id:4 = Error (Core_id_out_of_range { core_id = 4; capacity = 4 }));
  assert (Meepo_id.create ~layout ~core_id:(-1) = Error (Core_id_out_of_range { core_id = -1; capacity = 4 }));
  assert (Meepo_id.core_id (allocator_exn ~layout ~core_id:3) = 3)

(* Allocators of one space share nothing, so their identifiers cannot collide however they interleave. *)
let () =
  let layout = Layout.default in
  let first = allocator_exn ~layout ~core_id:0 and second = allocator_exn ~layout ~core_id:1 in
  let seen = Hashtbl.create 8192 in
  for _ = 1 to 2_000 do
    List.iter
      (fun allocator ->
        let id = Id.to_int (Meepo_id.allocate allocator) in
        assert (not (Hashtbl.mem seen id));
        Hashtbl.add seen id ())
      [ first; second; second; first ]
  done

(* With no sequence field every allocation landing on one source unit advances logical timing instead. *)
let () =
  let layout = layout_exn ~logical_timing_bits:58 ~sequence_bits:0 ~core_bits:4 in
  let allocator = allocator_exn ~layout ~core_id:5 in
  let previous = ref (-1) in
  for _ = 1 to 20_000 do
    let id = Meepo_id.allocate allocator in
    assert (Id.sequence ~layout id = 0);
    assert (Id.core_id ~layout id = 5);
    assert (Id.to_int id > !previous);
    previous := Id.to_int id
  done

(* A space with a single allocator needs neither the sequence nor the core field. *)
let () =
  let layout = layout_exn ~logical_timing_bits:62 ~sequence_bits:0 ~core_bits:0 in
  let allocator = allocator_exn ~layout ~core_id:0 in
  assert (Meepo_id.create ~layout ~core_id:1 = Error (Core_id_out_of_range { core_id = 1; capacity = 1 }));
  let first = Meepo_id.allocate allocator in
  let second = Meepo_id.allocate allocator in
  assert (Id.compare first second < 0);
  assert (Id.core_id ~layout first = 0 && Id.sequence ~layout first = 0)

(* A sequence field of two entries cannot absorb a tight loop, so the carry path runs constantly. Identifiers must stay unique
   and strictly increasing, logical timing must never go backwards, and the sequence must never overflow into it. *)
let () =
  let layout = layout_exn ~logical_timing_bits:54 ~sequence_bits:1 ~core_bits:4 in
  let capacity = Layout.sequence_capacity layout in
  let allocator = allocator_exn ~layout ~core_id:0 in
  let seen = Hashtbl.create 65_536 in
  let previous = ref (-1) in
  let timing = ref (-1) in
  let per_timing = ref 0 in
  let carried = ref false in
  for _ = 1 to 30_000 do
    let id = Meepo_id.allocate allocator in
    let key = Id.to_int id in
    assert (not (Hashtbl.mem seen key));
    Hashtbl.add seen key ();
    assert (key > !previous);
    previous := key;
    let current = Id.logical_timing ~layout id in
    assert (current >= !timing);
    assert (Id.sequence ~layout id < capacity);
    if current = !timing then incr per_timing
    else begin
      if !timing >= 0 && current = !timing + 1 then carried := true;
      timing := current;
      per_timing := 1
    end;
    assert (!per_timing <= capacity)
  done;
  assert !carried

(* Without a logical timing field the source is never read and the sequence is the whole identifier above the core id. *)
let () =
  let layout = layout_exn ~logical_timing_bits:0 ~sequence_bits:58 ~core_bits:4 in
  let first = allocator_exn ~layout ~core_id:0 and second = allocator_exn ~layout ~core_id:9 in
  let seen = Hashtbl.create 262_144 in
  let previous = Array.make 16 (-1) in
  for step = 1 to 50_000 do
    List.iter
      (fun allocator ->
        let id = Meepo_id.allocate allocator in
        let core = Meepo_id.core_id allocator in
        assert (Id.logical_timing ~layout id = 0);
        assert (Id.sequence ~layout id = step);
        assert (Id.core_id ~layout id = core);
        assert (Id.to_int id > previous.(core));
        previous.(core) <- Id.to_int id;
        let key = Id.to_int id in
        assert (not (Hashtbl.mem seen key));
        Hashtbl.add seen key ())
      [ first; second ]
  done;
  assert (Hashtbl.length seen = 100_000)
