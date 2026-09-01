module Blocking = Meepo_engine.Blocking
module Operation_id = Meepo_engine.Operation_id
module Router = Meepo_engine.Router
module Shard = Meepo_engine.Shard

let ok = function Ok value -> value | Error _ -> failwith "expected Ok"
let executed = function Shard.Rejected _ -> failwith "operation rejected" | Shard.Executed execution -> execution
let outcome response = ok (executed response).Shard.outcome
let register shard operation key = Shard.register_wait shard ~operation ~key
let push shard key values = Shard.push shard ~key ~values

let () =
  let router = ok (Router.create ~shard_count:1) in
  let shard = ok (Shard.create ~router ~id:(List.hd (Router.shard_ids router))) in
  let waiting = ok (Operation_id.of_int64 1L) in

  assert (outcome (register shard waiting "queue") = Blocking.Registered Blocking.Armed);
  assert (outcome (register shard waiting "queue") = Blocking.Existing Blocking.Armed);
  assert (outcome (register shard waiting "other") = Blocking.Registration_conflict);

  let arrival = executed (push shard "queue" [ "a" ]) in
  assert (ok arrival.outcome = 1);
  assert (List.length arrival.notifications = 1);
  assert (Operation_id.equal (List.hd arrival.notifications).operation waiting);

  let repeated = executed (push shard "queue" [ "b" ]) in
  assert (repeated.notifications = []);

  assert (outcome (Shard.rearm_wait shard waiting) = Blocking.Rearmed Blocking.Ready);
  assert (outcome (Shard.pop shard "queue") = Some "a");
  assert (outcome (Shard.pop shard "queue") = Some "b");
  assert (outcome (Shard.rearm_wait shard waiting) = Blocking.Rearmed Blocking.Armed);
  assert (outcome (Shard.unregister_wait shard waiting));
  assert (not (outcome (Shard.unregister_wait shard waiting)));
  assert (outcome (Shard.rearm_wait shard waiting) = Blocking.Not_registered);

  let drained = executed (push shard "queue" [ "c" ]) in
  assert (drained.notifications = []);

  let ready = ok (Operation_id.of_int64 2L) in
  assert (outcome (register shard ready "queue") = Blocking.Registered Blocking.Ready);
  ignore (executed (Shard.delete shard "queue"));
  assert (outcome (Shard.rearm_wait shard ready) = Blocking.Rearmed Blocking.Armed);

  let first = ok (Operation_id.of_int64 3L) in
  let second = ok (Operation_id.of_int64 4L) in
  ignore (executed (register shard first "fifo"));
  ignore (executed (register shard second "fifo"));
  let shared = executed (push shard "fifo" [ "x" ]) in
  assert (List.map (fun (item : Blocking.notification) -> item.operation) shared.notifications = [ first; second ])
