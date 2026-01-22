open Meepo_core.Engine.Shard

let () =
  let store = Store.create () in
  assert (Store.get store "key" = None);
  Store.set store "key" "value";
  assert (Store.get store "key" = Some "value");
  assert (Store.delete store "key");
  assert (not (Store.delete store "key"))
