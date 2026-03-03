type wrong_type = Operation.wrong_type = Wrong_type

module Unit = Unit

type t = unit Shard.t

let single_core = Shard.create

let submit shard unit =
  let outcomes, _ = Shard.run shard (Unit.operations unit) in
  Unit.decode unit outcomes

let is_quiescent shard = not (Shard.has_waiters shard)
