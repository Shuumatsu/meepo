type t = String | List

let compare left right = match (left, right) with String, String | List, List -> 0 | String, List -> -1 | List, String -> 1
let equal left right = compare left right = 0
