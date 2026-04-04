type mode = Shared | Exclusive
type t = int array

let max_bucket_bits = 30
let exclusive_bit = 1
let fibonacci_multiplier = 0x4F1BBCDCBFA53E0B
let bucket ~bucket_bits hash = if bucket_bits = 0 then 0 else (hash * fibonacci_multiplier) lsr (Sys.int_size - bucket_bits)
let index_count ~bucket_bits = 2 lsl bucket_bits
let bucket_of index = index lsr 1
let conflict left right = bucket_of left = bucket_of right && left lor right land exclusive_bit <> 0

let index ~bucket_bits (hash, mode) =
  (bucket ~bucket_bits hash lsl 1) lor match mode with Shared -> 0 | Exclusive -> exclusive_bit

let of_accesses ~bucket_bits accesses =
  let rec keep_strongest_per_bucket = function
    | shared :: (exclusive :: _ as rest) when bucket_of shared = bucket_of exclusive -> keep_strongest_per_bucket rest
    | index :: rest -> index :: keep_strongest_per_bucket rest
    | [] -> []
  in
  accesses |> List.map (index ~bucket_bits) |> List.sort_uniq Int.compare |> keep_strongest_per_bucket |> Array.of_list

let equal left right = Array.length left = Array.length right && Array.for_all2 Int.equal left right
let length = Array.length
let iter = Array.iter
let exists = Array.exists

let conflicts left right =
  let rec merge mine theirs =
    mine < Array.length left
    && theirs < Array.length right
    &&
    let order = Int.compare (bucket_of left.(mine)) (bucket_of right.(theirs)) in
    if order < 0 then merge (mine + 1) theirs
    else if order > 0 then merge mine (theirs + 1)
    else conflict left.(mine) right.(theirs) || merge (mine + 1) (theirs + 1)
  in
  merge 0 0

let conflicts_with_index access index = Array.exists (conflict index) access

let contenders index =
  let shared = index land lnot exclusive_bit in
  List.filter (conflict index) [ shared; shared lor exclusive_bit ]
