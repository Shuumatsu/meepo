type target = { rank : int; key : string }

type operation =
  | Pop of { keys : string list; side : List_request.side }
  | Move of { source : string; destination : string; pop_side : List_request.side; push_side : List_request.side }

type pop_result = { key : string; value : string }
type completion = Popped of pop_result | Moved of string
type attempt = Completed of completion | Would_block
type probe = Blocked | Available of target | Invalid_type of { target : target; actual : Value_kind.t }
type move_decision = Move_now | Move_would_block | Move_error of Error.t
type arm_state = Armed | Ready
type registration = Registered of arm_state | Existing of arm_state | Registration_conflict
type rearm = Rearmed of arm_state | Not_registered
type notification = { operation : Operation_id.t; shard : Shard_id.t }

let pop ~keys ~side = match keys with [] -> Error `Empty_key_list | _ -> Ok (Pop { keys; side })
let move ~source ~destination ~pop_side ~push_side = Move { source; destination; pop_side; push_side }

let access_plan router operation =
  let accesses =
    match operation with
    | Pop { keys; _ } -> List.map (fun key -> { Access_plan.key; mode = Write }) keys
    | Move { source; destination; _ } ->
        [ { Access_plan.key = source; mode = Write }; { Access_plan.key = destination; mode = Write } ]
  in
  Access_plan.create router accesses

let unique_targets keys =
  let seen = Hashtbl.create (List.length keys) in
  List.filter_map
    (fun (rank, key) ->
      if Hashtbl.mem seen key then None
      else (
        Hashtbl.add seen key ();
        Some { rank; key }))
    (List.mapi (fun rank key -> (rank, key)) keys)

let targets_for_shard router shard operation =
  let targets =
    match operation with Pop { keys; _ } -> unique_targets keys | Move { source; _ } -> [ { rank = 0; key = source } ]
  in
  List.filter (fun (target : target) -> Shard_id.equal (Router.route router target.key) shard) targets

let rank (target : target) = target.rank
let key (target : target) = target.key

let terminal_rank = function
  | Blocked -> None
  | Available target -> Some target.rank
  | Invalid_type { target; _ } -> Some target.rank

let earlier left right =
  match (terminal_rank left, terminal_rank right) with
  | None, _ -> right
  | _, None -> left
  | Some left_rank, Some right_rank when left_rank < right_rank -> left
  | Some left_rank, Some right_rank when right_rank < left_rank -> right
  | Some _, Some _ -> ( match (left, right) with Invalid_type _, _ -> left | _, Invalid_type _ -> right | _ -> left)

let earliest probes = List.fold_left earlier Blocked probes

let decide_move ~source_key ~source ~destination_key ~destination =
  match source with
  | List_request.Missing -> Move_would_block
  | Other actual -> Move_error (Error.Wrong_type { key = source_key; expected = Value_kind.List; actual })
  | Present _ -> (
      match destination with
      | List_request.Missing | Present _ -> Move_now
      | Other actual -> Move_error (Error.Wrong_type { key = destination_key; expected = Value_kind.List; actual }))
