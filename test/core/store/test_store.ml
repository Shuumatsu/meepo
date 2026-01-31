module Shard = Meepo_core.Engine.Shard

let () =
  let shard = Shard.create () in
  ignore (Shard.wait shard "work" 1 : Shard.Waiter_id.t);
  let cancelled = Shard.wait shard "work" 2 in
  assert (Shard.cancel shard cancelled = Some 2);
  let outcomes, handoffs = Shard.run shard [ Meepo_core.Engine.Operation.Push_back ("work", [ "item" ]) ] in
  assert (outcomes = [ Meepo_core.Engine.Operation.Pushed (Ok 1) ]);
  assert (handoffs = [ { Shard.waiter = 1; element = "item" } ]);
  assert (Shard.pop_front shard "work" = Ok None)
