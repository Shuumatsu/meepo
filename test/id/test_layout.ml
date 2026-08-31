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
  assert (
    Layout.create ~logical_timing_bits:(-1) ~sequence_bits:4 ~core_bits:4
    = Error (Negative { field = "logical_timing_bits"; bits = -1 }));
  assert (
    Layout.create ~logical_timing_bits:40 ~sequence_bits:(-1) ~core_bits:4
    = Error (Negative { field = "sequence_bits"; bits = -1 }));
  assert (
    Layout.create ~logical_timing_bits:40 ~sequence_bits:4 ~core_bits:(-1) = Error (Negative { field = "core_bits"; bits = -1 }));
  assert (Layout.create ~logical_timing_bits:0 ~sequence_bits:0 ~core_bits:4 = Error No_advancing_field);
  assert (
    Layout.create ~logical_timing_bits:budget ~sequence_bits:1 ~core_bits:0
    = Error (Budget_exceeded { requested = budget + 1; available = budget }));
  assert (Result.is_ok (Layout.create ~logical_timing_bits:budget ~sequence_bits:0 ~core_bits:0));
  assert (Result.is_ok (Layout.create ~logical_timing_bits:0 ~sequence_bits:budget ~core_bits:0));
  assert (Result.is_ok (Layout.create ~logical_timing_bits:1 ~sequence_bits:0 ~core_bits:0))
