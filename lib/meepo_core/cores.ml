module Core_id = struct
  type t = int

  let of_int index = index
  let to_int core = core
  let equal = Int.equal
  let pp = Format.pp_print_int
end

type 'message mailbox = { core : Core_id.t; cores : int; send : Core_id.t -> 'message -> unit }
