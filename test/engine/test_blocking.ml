module Blocking = Meepo_engine.Blocking
module Blocking_request = Meepo_engine.Blocking_request
module Key_request = Meepo_engine.Key_request
module List_request = Meepo_engine.List_request
module Local_request = Meepo_engine.Local_request
module Operation_id = Meepo_engine.Operation_id
module Router = Meepo_engine.Router
module Shard = Meepo_engine.Shard

let ok = function Ok value -> value | Error _ -> failwith "expected Ok"

let execute : type result. Shard.t -> result Local_request.t -> result Shard.execution =
 fun shard request ->
  match Shard.execute shard request with Rejected _ -> failwith "request rejected" | Executed execution -> execution

let outcome execution = ok execution.Shard.outcome
let blocking request = Local_request.Blocking request
let register operation key = blocking (Blocking_request.Register { operation; key })
let push key values = Local_request.List (List_request.Push { key; values })

let () =
  let router = ok (Router.create ~shard_count:1) in
  let shard = ok (Shard.create ~router ~id:(List.hd (Router.shard_ids router))) in
  let waiting = ok (Operation_id.of_int64 1L) in

  assert (outcome (execute shard (register waiting "queue")) = Blocking.Registered Blocking.Armed);
  assert (outcome (execute shard (register waiting "queue")) = Blocking.Existing Blocking.Armed);
  assert (outcome (execute shard (register waiting "other")) = Blocking.Registration_conflict);

  let arrival = execute shard (push "queue" [ "a" ]) in
  assert (outcome arrival = 1);
  assert (List.length arrival.notifications = 1);
  assert (Operation_id.equal (List.hd arrival.notifications).operation waiting);

  let repeated = execute shard (push "queue" [ "b" ]) in
  assert (repeated.notifications = []);

  assert (outcome (execute shard (blocking (Blocking_request.Rearm waiting))) = Blocking.Rearmed Blocking.Ready);
  assert (outcome (execute shard (Local_request.List (List_request.Pop "queue"))) = Some "a");
  assert (outcome (execute shard (Local_request.List (List_request.Pop "queue"))) = Some "b");
  assert (outcome (execute shard (blocking (Blocking_request.Rearm waiting))) = Blocking.Rearmed Blocking.Armed);
  assert (outcome (execute shard (blocking (Blocking_request.Unregister waiting))));
  assert (not (outcome (execute shard (blocking (Blocking_request.Unregister waiting)))));
  assert (outcome (execute shard (blocking (Blocking_request.Rearm waiting))) = Blocking.Not_registered);

  let drained = execute shard (push "queue" [ "c" ]) in
  assert (drained.notifications = []);

  let ready = ok (Operation_id.of_int64 2L) in
  assert (outcome (execute shard (register ready "queue")) = Blocking.Registered Blocking.Ready);
  ignore (execute shard (Local_request.Key (Key_request.Delete "queue")));
  assert (outcome (execute shard (blocking (Blocking_request.Rearm ready))) = Blocking.Rearmed Blocking.Armed);

  let first = ok (Operation_id.of_int64 3L) in
  let second = ok (Operation_id.of_int64 4L) in
  ignore (execute shard (register first "fifo"));
  ignore (execute shard (register second "fifo"));
  let shared = execute shard (push "fifo" [ "x" ]) in
  assert (List.map (fun (item : Blocking.notification) -> item.operation) shared.notifications = [ first; second ])
