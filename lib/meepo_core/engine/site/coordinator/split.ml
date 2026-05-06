type t = { shards : Cores.Core_id.t array; part_of_operation : int array }

let position shards shard =
  let rec search index = if Cores.Core_id.equal shards.(index) shard then index else search (index + 1) in
  search 0

let route operations ~cores =
  let shards = Dynarray.create () in
  let part_of operation =
    let shard = Routing.shard_of (Operation.key operation) ~cores in
    match Dynarray.find_index (Cores.Core_id.equal shard) shards with
    | Some part -> part
    | None ->
        Dynarray.add_last shards shard;
        Dynarray.length shards - 1
  in
  let part_of_operation = Array.of_list (List.map part_of operations) in
  { shards = Dynarray.to_array shards; part_of_operation }

let shards split = Array.to_list split.shards
let shard split part = split.shards.(part)
let part_count split = Array.length split.shards
let part_on split shard = position split.shards shard
let part split operations part = List.filteri (fun position _ -> split.part_of_operation.(position) = part) operations

let reassemble split outcomes_by_part =
  let remaining = Array.of_list outcomes_by_part in
  let next part =
    match remaining.(part) with
    | outcome :: rest ->
        remaining.(part) <- rest;
        outcome
    | [] -> invalid_arg "Split.reassemble: a part answered fewer operations than it holds"
  in
  List.rev (Array.fold_left (fun reassembled part -> next part :: reassembled) [] split.part_of_operation)
