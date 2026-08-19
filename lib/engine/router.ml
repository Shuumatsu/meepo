type t = { shard_count : int }
type error = Invalid_shard_count of int

let create ~shard_count = if shard_count <= 0 then Error (Invalid_shard_count shard_count) else Ok { shard_count }
let shard_count router = router.shard_count
let shard_ids router = List.init router.shard_count (fun id -> Option.get (Shard_id.of_int id))

let hash key =
  let hash = ref 0xcbf29ce484222325L in
  String.iter
    (fun byte ->
      hash := Int64.logxor !hash (Int64.of_int (Char.code byte));
      hash := Int64.mul !hash 0x100000001b3L)
    key;
  !hash

let route router key =
  let remainder = Int64.unsigned_rem (hash key) (Int64.of_int router.shard_count) in
  Option.get (Shard_id.of_int (Int64.to_int remainder))

let contains router shard =
  let id = Shard_id.to_int shard in
  id >= 0 && id < router.shard_count
