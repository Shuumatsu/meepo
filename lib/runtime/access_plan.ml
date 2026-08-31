module Access = Meepo_engine.Access
module Router = Meepo_engine.Router
module Shard_id = Meepo_engine.Shard_id

type occurrence = { position : int; key : string; mode : Access.mode; shard : Shard_id.t }
type shard_access = { shard : Shard_id.t; accesses : Access.t list }

module Shard_map = Map.Make (struct
  type t = Shard_id.t

  let compare = Shard_id.compare
end)

module Key_map = Map.Make (String)

type t = { occurrences : occurrence list; by_shard : shard_access list }

let dominant left right =
  match (left, right) with Access.Write, _ | _, Access.Write -> Access.Write | Read, Read -> Access.Read

let create router accesses =
  let occurrences =
    List.mapi (fun position ({ key; mode } : Access.t) -> { position; key; mode; shard = Router.route router key }) accesses
  in
  let normalized =
    List.fold_left
      (fun shards (occurrence : occurrence) ->
        let keys = Option.value (Shard_map.find_opt occurrence.shard shards) ~default:Key_map.empty in
        let mode =
          match Key_map.find_opt occurrence.key keys with
          | None -> occurrence.mode
          | Some previous -> dominant previous occurrence.mode
        in
        Shard_map.add occurrence.shard (Key_map.add occurrence.key mode keys) shards)
      Shard_map.empty occurrences
  in
  let by_shard =
    Shard_map.bindings normalized
    |> List.map (fun (shard, keys) ->
        let accesses = Key_map.bindings keys |> List.map (fun (key, mode) -> { Access.key; mode }) in
        { shard; accesses })
  in
  { occurrences; by_shard }

let occurrences plan = plan.occurrences
let participants plan = List.map (fun item -> item.shard) plan.by_shard
let for_shard plan shard = List.find_opt (fun item -> Shard_id.equal item.shard shard) plan.by_shard
let is_single_shard plan = match plan.by_shard with [ _ ] -> true | _ -> false
