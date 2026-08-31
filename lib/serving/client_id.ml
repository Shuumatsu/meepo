type t = int

let to_int identifier = identifier
let compare = Int.compare
let equal = Int.equal
let pp formatter identifier = Format.pp_print_int formatter identifier

module Internal = struct
  let last = ref 0

  let fresh () =
    incr last;
    !last
end
