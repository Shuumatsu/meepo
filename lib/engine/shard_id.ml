type t = int

let of_int value = if value < 0 then None else Some value
let to_int value = value
let compare = Int.compare
let equal = Int.equal
