type t = { logical_timing_bits : int; sequence_bits : int; slot_bits : int }

type error =
  | Negative of { field : string; bits : int }
  | No_advancing_field
  | Budget_exceeded of { requested : int; available : int }

let usable_bits = Sys.int_size - 1

let create ~sequence_bits ~slot_bits =
  let requested = sequence_bits + slot_bits in
  if sequence_bits < 0 then Error (Negative { field = "sequence_bits"; bits = sequence_bits })
  else if slot_bits < 0 then Error (Negative { field = "slot_bits"; bits = slot_bits })
  else if requested > usable_bits then Error (Budget_exceeded { requested; available = usable_bits })
  else if slot_bits = usable_bits then Error No_advancing_field
  else Ok { logical_timing_bits = usable_bits - requested; sequence_bits; slot_bits }

let untimed ~slot_bits =
  if slot_bits < 0 then Error (Negative { field = "slot_bits"; bits = slot_bits })
  else if slot_bits > usable_bits then Error (Budget_exceeded { requested = slot_bits; available = usable_bits })
  else create ~sequence_bits:(usable_bits - slot_bits) ~slot_bits

let default = match create ~sequence_bits:4 ~slot_bits:4 with Ok layout -> layout | Error _ -> invalid_arg "Layout.default"
let logical_timing_bits layout = layout.logical_timing_bits
let sequence_bits layout = layout.sequence_bits
let slot_bits layout = layout.slot_bits
let slot_capacity layout = 1 lsl layout.slot_bits
let sequence_capacity layout = 1 lsl layout.sequence_bits
