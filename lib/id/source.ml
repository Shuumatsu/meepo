external ticks : unit -> int = "meepo_id_source_ticks" [@@noalloc]

let baseline = ticks ()
let[@inline] now () = ticks () - baseline
