module Store = Meepo_storage.Store

type state = Armed | Notified
type entry = { operation : Operation_id.t; key : string; mutable state : state; sequence : int64 }

module Operation_table = Hashtbl.Make (struct
  type t = Operation_id.t

  let equal = Operation_id.equal
  let hash id = Int64.hash (Operation_id.to_int64 id)
end)

type t = { entries : entry Operation_table.t; by_key : (string, Operation_id.t list) Hashtbl.t; mutable next_sequence : int64 }

let create () = { entries = Operation_table.create 32; by_key = Hashtbl.create 64; next_sequence = 0L }
let state = function Armed -> Blocking.Armed | Notified -> Ready
let inspect store key = if Store.present store key then Notified else Armed

let register registry ~store ~operation ~key =
  match Operation_table.find_opt registry.entries operation with
  | Some entry -> if String.equal entry.key key then Blocking.Existing (state entry.state) else Registration_conflict
  | None ->
      let entry = { operation; key; state = inspect store key; sequence = registry.next_sequence } in
      registry.next_sequence <- Int64.succ registry.next_sequence;
      Operation_table.add registry.entries operation entry;
      Hashtbl.replace registry.by_key key (operation :: Option.value (Hashtbl.find_opt registry.by_key key) ~default:[]);
      Registered (state entry.state)

let rearm registry ~store operation =
  match Operation_table.find_opt registry.entries operation with
  | None -> Blocking.Not_registered
  | Some entry ->
      entry.state <- inspect store entry.key;
      Rearmed (state entry.state)

let unregister registry operation =
  match Operation_table.find_opt registry.entries operation with
  | None -> false
  | Some entry ->
      (match Hashtbl.find_opt registry.by_key entry.key with
      | None -> ()
      | Some operations -> (
          match List.filter (fun waiting -> not (Operation_id.equal waiting operation)) operations with
          | [] -> Hashtbl.remove registry.by_key entry.key
          | remaining -> Hashtbl.replace registry.by_key entry.key remaining));
      Operation_table.remove registry.entries operation;
      true

let notify_changed registry ~store ~shard key =
  Option.value (Hashtbl.find_opt registry.by_key key) ~default:[]
  |> List.filter_map (Operation_table.find_opt registry.entries)
  |> List.sort (fun left right -> Int64.compare left.sequence right.sequence)
  |> List.filter_map (fun entry ->
      match entry.state with
      | Notified -> None
      | Armed when Store.present store key ->
          entry.state <- Notified;
          Some { Blocking.operation = entry.operation; shard }
      | Armed -> None)
