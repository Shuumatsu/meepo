let seed = 0x6d6565706f
let hash_bits = 30

let hash_tag key =
  match String.index_opt key '{' with
  | None -> key
  | Some opening -> (
      match String.index_from_opt key (opening + 1) '}' with
      | Some closing when closing > opening + 1 -> String.sub key (opening + 1) (closing - opening - 1)
      | Some _ | None -> key)

let shard_of key ~cores = Cores.Core_id.of_int ((Hashtbl.seeded_hash seed (hash_tag key) * cores) lsr hash_bits)
