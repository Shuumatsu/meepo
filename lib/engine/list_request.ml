type side = Meepo_storage.List_value.side = Left | Right
type insert_position = Meepo_storage.List_value.insert_position = Before | After
type push_mode = Create | Only_if_exists
type insert_outcome = Key_missing | Pivot_missing | Inserted of int
type state = Missing | Present of { length : int } | Other of Value_kind.t
type reserve_outcome = Source_empty | Reserved of string | Already_reserved of string | Reservation_conflict
type resolution = Resolved | Reservation_missing | Resolution_conflict

type _ t =
  | Inspect : string -> state t
  | Push : { key : string; side : side; values : string list; mode : push_mode } -> int t
  | Pop : { key : string; side : side } -> string option t
  | Length : string -> int t
  | Index : { key : string; index : int } -> string option t
  | Range : { key : string; start : int; stop : int } -> string list t
  | Set : { key : string; index : int; value : string } -> unit t
  | Insert : { key : string; position : insert_position; pivot : string; value : string } -> insert_outcome t
  | Remove : { key : string; value : string; count : int } -> int t
  | Trim : { key : string; start : int; stop : int } -> unit t
  | Move_local : { source : string; destination : string; pop_side : side; push_side : side } -> string option t
  | Reserve_pop : { operation : Operation_id.t; key : string; side : side } -> reserve_outcome t
  | Commit_pop : { operation : Operation_id.t; key : string } -> resolution t
  | Rollback_pop : { operation : Operation_id.t; key : string } -> resolution t

let accesses : type result. result t -> Access_plan.access list =
 fun request ->
  let read key = [ { Access_plan.key; mode = Read } ] in
  let write key = [ { Access_plan.key; mode = Write } ] in
  match request with
  | Inspect key -> read key
  | Length key -> read key
  | Index { key; _ } -> read key
  | Range { key; _ } -> read key
  | Push { key; _ }
  | Pop { key; _ }
  | Set { key; _ }
  | Insert { key; _ }
  | Remove { key; _ }
  | Trim { key; _ }
  | Reserve_pop { key; _ }
  | Commit_pop { key; _ }
  | Rollback_pop { key; _ } ->
      write key
  | Move_local { source; destination; _ } ->
      [ { Access_plan.key = source; mode = Write }; { Access_plan.key = destination; mode = Write } ]
