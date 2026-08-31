type t = { logical_timing_bits : int; sequence_bits : int; core_bits : int }

type error =
  | Negative of { field : string; bits : int }
  | No_advancing_field
  | Budget_exceeded of { requested : int; available : int }

let usable_bits = 62

let create ~logical_timing_bits ~sequence_bits ~core_bits =
  let requested = logical_timing_bits + sequence_bits + core_bits in
  if logical_timing_bits < 0 then Error (Negative { field = "logical_timing_bits"; bits = logical_timing_bits })
  else if sequence_bits < 0 then Error (Negative { field = "sequence_bits"; bits = sequence_bits })
  else if core_bits < 0 then Error (Negative { field = "core_bits"; bits = core_bits })
  else if logical_timing_bits + sequence_bits < 1 then Error No_advancing_field
  else if requested > usable_bits then Error (Budget_exceeded { requested; available = usable_bits })
  else Ok { logical_timing_bits; sequence_bits; core_bits }

let default =
  match create ~logical_timing_bits:54 ~sequence_bits:4 ~core_bits:4 with
  | Ok layout -> layout
  | Error _ -> invalid_arg "Layout.default"

(* The logical timing and sequence fields together hold the top bits of the source, so the field cannot overflow before the
   source itself does. Bits spent on core ids are bits of source range given up. *)
let source_shift layout = usable_bits - layout.logical_timing_bits - layout.sequence_bits
let logical_timing_bits layout = layout.logical_timing_bits
let sequence_bits layout = layout.sequence_bits
let core_bits layout = layout.core_bits
let core_capacity layout = 1 lsl layout.core_bits
let sequence_capacity layout = 1 lsl layout.sequence_bits
