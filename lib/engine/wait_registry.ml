type state = Armed | Notified
type entry = { operation : Operation_id.t; targets : Blocking.target list; mutable state : state; sequence : int64 }

module Operation_table = Hashtbl.Make (struct
  type t = Operation_id.t

  let equal = Operation_id.equal
  let hash id = Int64.hash (Operation_id.to_int64 id)
end)

type t = { entries : entry Operation_table.t; by_key : (string, Operation_id.t list) Hashtbl.t; mutable next_sequence : int64 }

let create () = { entries = Operation_table.create 32; by_key = Hashtbl.create 64; next_sequence = 0L }
let state = function Armed -> Blocking.Armed | Notified -> Ready
let terminal = function Blocking.Blocked -> false | Available _ | Invalid_type _ -> true
let inspect keyspace ~now targets = if terminal (Keyspace.probe keyspace ~now targets) then Notified else Armed
let target_equal left right = Blocking.rank left = Blocking.rank right && String.equal (Blocking.key left) (Blocking.key right)

let rec targets_equal left right =
  match (left, right) with
  | [], [] -> true
  | left :: left_rest, right :: right_rest -> target_equal left right && targets_equal left_rest right_rest
  | [], _ :: _ | _ :: _, [] -> false

let index_entry registry entry =
  List.iter
    (fun target ->
      let key = Blocking.key target in
      let operations = Option.value (Hashtbl.find_opt registry.by_key key) ~default:[] in
      Hashtbl.replace registry.by_key key (entry.operation :: operations))
    entry.targets

let register registry ~keyspace ~now ~operation ~targets =
  match Operation_table.find_opt registry.entries operation with
  | Some entry -> if targets_equal entry.targets targets then Blocking.Existing (state entry.state) else Registration_conflict
  | None ->
      let entry = { operation; targets; state = inspect keyspace ~now targets; sequence = registry.next_sequence } in
      registry.next_sequence <- Int64.succ registry.next_sequence;
      Operation_table.add registry.entries operation entry;
      index_entry registry entry;
      Registered (state entry.state)

let rearm registry ~keyspace ~now operation =
  match Operation_table.find_opt registry.entries operation with
  | None -> Blocking.Not_registered
  | Some entry ->
      entry.state <- inspect keyspace ~now entry.targets;
      Rearmed (state entry.state)

let remove_from_index registry entry =
  List.iter
    (fun target ->
      let key = Blocking.key target in
      match Hashtbl.find_opt registry.by_key key with
      | None -> ()
      | Some operations ->
          let remaining = List.filter (fun operation -> not (Operation_id.equal operation entry.operation)) operations in
          if remaining = [] then Hashtbl.remove registry.by_key key else Hashtbl.replace registry.by_key key remaining)
    entry.targets

let unregister registry operation =
  match Operation_table.find_opt registry.entries operation with
  | None -> false
  | Some entry ->
      remove_from_index registry entry;
      Operation_table.remove registry.entries operation;
      true

let affected registry changed_keys =
  let operations = Operation_table.create 16 in
  let seen_keys = Hashtbl.create (List.length changed_keys) in
  List.iter
    (fun key ->
      if not (Hashtbl.mem seen_keys key) then (
        Hashtbl.add seen_keys key ();
        Option.iter
          (List.iter (fun operation -> Operation_table.replace operations operation ()))
          (Hashtbl.find_opt registry.by_key key)))
    changed_keys;
  Operation_table.to_seq_keys operations |> List.of_seq
  |> List.filter_map (Operation_table.find_opt registry.entries)
  |> List.sort (fun left right -> Int64.compare left.sequence right.sequence)

let notify_changed registry ~keyspace ~now ~shard changed_keys =
  affected registry changed_keys
  |> List.filter_map (fun entry ->
      match entry.state with
      | Notified -> None
      | Armed ->
          if terminal (Keyspace.probe keyspace ~now entry.targets) then (
            entry.state <- Notified;
            Some { Blocking.operation = entry.operation; shard })
          else None)
