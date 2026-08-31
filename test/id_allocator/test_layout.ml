module Layout = Meepo_id_allocator.Layout

let () =
  assert (Layout.logical_timing_bits Layout.default = 54);
  assert (Layout.sequence_bits Layout.default = 4);
  assert (Layout.slot_bits Layout.default = 4);
  assert (Layout.slot_capacity Layout.default = 16);
  assert (Layout.sequence_capacity Layout.default = 16);
  assert (
    Layout.logical_timing_bits Layout.default + Layout.sequence_bits Layout.default + Layout.slot_bits Layout.default
    = Layout.usable_bits)

let () =
  let budget = Layout.usable_bits in
  assert (Layout.create ~sequence_bits:(-1) ~slot_bits:4 = Error (Negative { field = "sequence_bits"; bits = -1 }));
  assert (Layout.create ~sequence_bits:4 ~slot_bits:(-1) = Error (Negative { field = "slot_bits"; bits = -1 }));
  assert (
    Layout.create ~sequence_bits:budget ~slot_bits:1 = Error (Budget_exceeded { requested = budget + 1; available = budget }));
  assert (Layout.create ~sequence_bits:0 ~slot_bits:budget = Error No_advancing_field);
  assert (Result.is_ok (Layout.create ~sequence_bits:0 ~slot_bits:0));
  assert (Result.is_ok (Layout.create ~sequence_bits:budget ~slot_bits:0))

(* Logical timing takes exactly what the other two leave. *)
let () =
  let budget = Layout.usable_bits in
  List.iter
    (fun (sequence_bits, slot_bits) ->
      match Layout.create ~sequence_bits ~slot_bits with
      | Error _ -> assert false
      | Ok layout ->
          assert (Layout.sequence_bits layout = sequence_bits);
          assert (Layout.slot_bits layout = slot_bits);
          assert (Layout.logical_timing_bits layout = budget - sequence_bits - slot_bits);
          assert (Layout.logical_timing_bits layout + Layout.sequence_bits layout + Layout.slot_bits layout = budget))
    [ (0, 0); (4, 4); (budget, 0); (budget - 1, 1); (10, 6) ]

(* [untimed] leaves logical timing nothing and the sequence the rest. *)
let () =
  let budget = Layout.usable_bits in
  List.iter
    (fun slot_bits ->
      match Layout.untimed ~slot_bits with
      | Error _ -> assert false
      | Ok layout ->
          assert (Layout.logical_timing_bits layout = 0);
          assert (Layout.slot_bits layout = slot_bits);
          assert (Layout.sequence_bits layout = budget - slot_bits))
    [ 0; 1; 8; budget - 1 ];
  assert (Layout.untimed ~slot_bits:(-1) = Error (Negative { field = "slot_bits"; bits = -1 }));
  assert (Layout.untimed ~slot_bits:budget = Error No_advancing_field);
  assert (Layout.untimed ~slot_bits:(budget + 1) = Error (Budget_exceeded { requested = budget + 1; available = budget }))
