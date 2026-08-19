module Value = Meepo_storage.String_value

let ok = function Ok value -> value | Error _ -> failwith "expected Ok"

let () =
  let value = Value.create "foobar" in
  assert (Value.length value = 6);
  assert (Value.range value ~start:(-3) ~stop:(-1) = "bar");
  assert (Value.range value ~start:20 ~stop:30 = "");
  assert (Value.append value "!" = 7);
  assert (Value.to_string value = "foobar!");
  assert (ok (Value.set_range value ~offset:1 "OO") = 7);
  assert (Value.to_string value = "fOObar!");
  assert (Value.set_range value ~offset:(-1) "x" = Error Value.Negative_offset);

  let padded = Value.empty () in
  assert (ok (Value.set_range padded ~offset:2 "x") = 3);
  assert (Value.to_string padded = "\000\000x");
  assert (ok (Value.set_range padded ~offset:20 "") = 3);
  assert (ok (Value.set_bit padded ~offset:9 ~bit:1) = 0);
  assert (ok (Value.get_bit padded ~offset:9) = 1);
  assert (ok (Value.get_bit padded ~offset:99) = 0);
  assert (Value.set_bit padded ~offset:0 ~bit:2 = Error (Value.Invalid_bit 2));

  let bits = Value.create "\000\255" in
  assert (Value.bit_count bits = 8);
  assert (Value.bit_count ~range:(1, 1) bits = 8);
  assert (ok (Value.bit_pos bits ~bit:1 ()) = 8);
  assert (ok (Value.bit_pos (Value.create "\255") ~bit:0 ()) = 8);
  assert (ok (Value.bit_pos (Value.create "\255") ~bit:0 ~range:(0, Some 0) ()) = -1);

  let combined = ok (Value.combine_bits Value.And [ Value.create "\255\255"; Value.create "\015" ]) in
  assert (Value.to_string combined = "\015\000");
  let inverted = ok (Value.combine_bits Value.Not [ Value.create "\240" ]) in
  assert (Value.to_string inverted = "\015");
  assert (Value.combine_bits Value.Not [] = Error Value.Invalid_bit_operation);

  let integer = Value.create "5" in
  assert (ok (Value.incr_by integer 3L) = 8L);
  assert (Value.to_string integer = "8");
  assert (Value.incr_by (Value.create "abc") 1L = Error Value.Not_an_integer);
  let maximum = Value.create (Int64.to_string Int64.max_int) in
  assert (Value.incr_by maximum 1L = Error Value.Integer_overflow);
  assert (Value.to_string maximum = Int64.to_string Int64.max_int);

  let decimal = Value.create "8" in
  assert (ok (Value.incr_by_float decimal 0.5) = 8.5);
  assert (Value.to_string decimal = "8.5");
  assert (Value.incr_by_float (Value.create "nan") 1. = Error Value.Not_a_float)
