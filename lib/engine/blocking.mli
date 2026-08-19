type target = private { rank : int; key : string }

type operation = private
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

val pop : keys:string list -> side:List_request.side -> (operation, [ `Empty_key_list ]) result
val move : source:string -> destination:string -> pop_side:List_request.side -> push_side:List_request.side -> operation
val access_plan : Router.t -> operation -> Access_plan.t
val targets_for_shard : Router.t -> Shard_id.t -> operation -> target list
val rank : target -> int
val key : target -> string
val earliest : probe list -> probe

val decide_move :
  source_key:string -> source:List_request.state -> destination_key:string -> destination:List_request.state -> move_decision
