type t = { core : int; cores : int; core_bits : int; mutable last : int; physical : unit -> int }

let rec bit_length value = if value = 0 then 0 else 1 + bit_length (value lsr 1)

let create ~here ~cores ~physical =
  { core = Cores.Core_id.to_int here; cores; core_bits = bit_length (cores - 1); last = 0; physical }

let next clock =
  clock.last <- max (clock.physical ()) (clock.last + 1);
  let tie = (clock.core + clock.last) mod clock.cores in
  Vll.Sort_key.of_int ((clock.last lsl clock.core_bits) lor tie)

let observe clock key = clock.last <- max clock.last (Vll.Sort_key.to_int key lsr clock.core_bits)
let watermark clock = Vll.Sort_key.of_int (clock.last lsl clock.core_bits)
