module Router = Meepo_engine.Router
module Shard = Meepo_engine.Shard
module Store = Meepo_storage.Store
module Value_kind = Meepo_storage.Value_kind

let ok = function Ok value -> value | Error _ -> failwith "expected Ok"
let executed = function Shard.Rejected _ -> failwith "operation rejected" | Shard.Executed execution -> execution

let outcome response =
  let execution = executed response in
  assert (execution.Shard.notifications = []);
  execution.Shard.outcome

let () =
  let router = ok (Router.create ~shard_count:1) in
  let shard = ok (Shard.create ~router ~id:(List.hd (Router.shard_ids router))) in

  assert (outcome (Shard.get shard "text") = Ok None);
  assert (outcome (Shard.set shard ~key:"text" ~value:"hello") = Ok ());
  assert (outcome (Shard.get shard "text") = Ok (Some "hello"));
  assert (outcome (Shard.delete shard "text") = Ok true);
  assert (outcome (Shard.get shard "text") = Ok None);

  assert (outcome (Shard.push shard ~key:"queue" ~values:[ "a"; "b" ]) = Ok 2);
  assert (outcome (Shard.pop shard "queue") = Ok (Some "a"));
  assert (outcome (Shard.pop shard "queue") = Ok (Some "b"));
  assert (outcome (Shard.pop shard "queue") = Ok None);
  assert (outcome (Shard.delete shard "queue") = Ok false);

  assert (outcome (Shard.push shard ~key:"typed" ~values:[ "a" ]) = Ok 1);
  assert (
    outcome (Shard.get shard "typed") = Error (Store.Wrong_type { key = "typed"; expected = Value_kind.String; actual = List }))
