open Meepo_core.Engine.Shard

let () =
  let store = Store.create () in
  assert (Store.get store "key" = Ok None);
  Store.set store "key" "value";
  assert (Store.get store "key" = Ok (Some "value"));
  assert (Store.delete store "key");
  assert (not (Store.delete store "key"));
  assert (Store.push_back store "list" [ "a"; "b" ] = Ok { Store.length = 2; created = true });
  assert (Store.get store "list" = Error Meepo_core.Engine.Operation.Wrong_type);
  assert (Store.pop_front store "list" = Ok (Some "a"));
  assert (Store.pop_front store "list" = Ok (Some "b"));
  assert (Store.pop_front store "list" = Ok None)
