type t = int64
type error = Negative

let of_int64 value = if value < 0L then Error Negative else Ok value
let to_int64 value = value
let compare = Int64.compare
let equal = Int64.equal
