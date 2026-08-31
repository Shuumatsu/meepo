module Layout = Meepo_id.Layout

let () =
  assert (Layout.logical_timing_bits Layout.default = 54);
  assert (Layout.sequence_bits Layout.default = 4);
  assert (Layout.core_bits Layout.default = 4);
  assert (Layout.core_capacity Layout.default = 16);
  assert (Layout.sequence_capacity Layout.default = 16);
  assert (
    Layout.logical_timing_bits Layout.default + Layout.sequence_bits Layout.default + Layout.core_bits Layout.default
    = Layout.usable_bits)

let () =
  let budget = Layout.usable_bits in
  assert (Layout.create ~sequence_bits:(-1) ~core_bits:4 = Error (Negative { field = "sequence_bits"; bits = -1 }));
  assert (Layout.create ~sequence_bits:4 ~core_bits:(-1) = Error (Negative { field = "core_bits"; bits = -1 }));
  assert (
    Layout.create ~sequence_bits:budget ~core_bits:1 = Error (Budget_exceeded { requested = budget + 1; available = budget }));
  assert (Layout.create ~sequence_bits:0 ~core_bits:budget = Error No_advancing_field);
  assert (Result.is_ok (Layout.create ~sequence_bits:0 ~core_bits:0));
  assert (Result.is_ok (Layout.create ~sequence_bits:budget ~core_bits:0))

(* Logical timing takes exactly what the other two leave. *)
let () =
  let budget = Layout.usable_bits in
  List.iter
    (fun (sequence_bits, core_bits) ->
      match Layout.create ~sequence_bits ~core_bits with
      | Error _ -> assert false
      | Ok layout ->
          assert (Layout.sequence_bits layout = sequence_bits);
          assert (Layout.core_bits layout = core_bits);
          assert (Layout.logical_timing_bits layout = budget - sequence_bits - core_bits);
          assert (Layout.logical_timing_bits layout + Layout.sequence_bits layout + Layout.core_bits layout = budget))
    [ (0, 0); (4, 4); (budget, 0); (budget - 1, 1); (10, 6) ]
