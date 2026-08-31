type t = { logical_timing_bits : int; sequence_bits : int; core_bits : int }

type error =
  | Negative of { field : string; bits : int }
  | No_advancing_field
  | Budget_exceeded of { requested : int; available : int }

let usable_bits = Sys.int_size - 1

let create ~sequence_bits ~core_bits =
  let requested = sequence_bits + core_bits in
  if sequence_bits < 0 then Error (Negative { field = "sequence_bits"; bits = sequence_bits })
  else if core_bits < 0 then Error (Negative { field = "core_bits"; bits = core_bits })
  else if requested > usable_bits then Error (Budget_exceeded { requested; available = usable_bits })
  else if core_bits = usable_bits then Error No_advancing_field
  else Ok { logical_timing_bits = usable_bits - requested; sequence_bits; core_bits }

let default = match create ~sequence_bits:4 ~core_bits:4 with Ok layout -> layout | Error _ -> invalid_arg "Layout.default"
let logical_timing_bits layout = layout.logical_timing_bits
let sequence_bits layout = layout.sequence_bits
let core_bits layout = layout.core_bits
let core_capacity layout = 1 lsl layout.core_bits
let sequence_capacity layout = 1 lsl layout.sequence_bits
