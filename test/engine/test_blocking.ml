module Blocking = Meepo_engine.Blocking
module Blocking_request = Meepo_engine.Blocking_request
module Expiry = Meepo_engine.Expiry
module Key_request = Meepo_engine.Key_request
module List_request = Meepo_engine.List_request
module Local_request = Meepo_engine.Local_request
module Operation_id = Meepo_engine.Operation_id
module Router = Meepo_engine.Router
module Shard = Meepo_engine.Shard
module Shard_id = Meepo_engine.Shard_id
module String_request = Meepo_engine.String_request
module Time = Meepo_engine.Time

let ok = function Ok value -> value | Error _ -> failwith "expected Ok"
let instant value = ok (Time.Instant.of_monotonic_ms value)

let execute : type result. Shard.t -> Time.Instant.t -> result Local_request.t -> result Shard.execution =
 fun shard now request ->
  match Shard.execute shard ~now request with Rejected _ -> failwith "request rejected" | Executed execution -> execution

let outcome execution = ok execution.Shard.outcome

let key_for router shard prefix =
  let rec search index =
    let key = prefix ^ string_of_int index in
    if Shard_id.equal (Router.route router key) shard then key else search (index + 1)
  in
  search 0

let () =
  let router = ok (Router.create ~shard_count:1) in
  let shard_id = List.hd (Router.shard_ids router) in
  let shard = ok (Shard.create ~router ~id:shard_id) in
  let now = instant 0L in
  let operation = ok (Blocking.pop ~keys:[ "queue" ] ~side:List_request.Left) in
  let targets = Blocking.targets_for_shard router shard_id operation in
  let operation_id = ok (Operation_id.of_int64 1L) in

  let attempt = execute shard now (Local_request.Blocking (Blocking_request.Attempt_local operation)) in
  assert (outcome attempt = Blocking.Would_block);
  let registration =
    execute shard now (Local_request.Blocking (Blocking_request.Register { operation = operation_id; targets }))
  in
  assert (outcome registration = Blocking.Registered Blocking.Armed);

  let first_push =
    execute shard now (Local_request.List (List_request.Push { key = "queue"; side = Right; values = [ "a" ]; mode = Create }))
  in
  assert (outcome first_push = 1);
  assert (List.length first_push.notifications = 1);
  let notification = List.hd first_push.notifications in
  assert (Operation_id.equal notification.operation operation_id);
  let second_push =
    execute shard now (Local_request.List (List_request.Push { key = "queue"; side = Right; values = [ "b" ]; mode = Create }))
  in
  assert (second_push.notifications = []);

  let first_pop = execute shard now (Local_request.Blocking (Blocking_request.Attempt_local operation)) in
  assert (outcome first_pop = Blocking.Completed (Blocking.Popped { key = "queue"; value = "a" }));
  let rearmed = execute shard now (Local_request.Blocking (Blocking_request.Rearm operation_id)) in
  assert (outcome rearmed = Blocking.Rearmed Blocking.Ready);
  let second_pop = execute shard now (Local_request.Blocking (Blocking_request.Attempt_local operation)) in
  assert (outcome second_pop = Blocking.Completed (Blocking.Popped { key = "queue"; value = "b" }));
  assert (outcome (execute shard now (Local_request.Blocking (Blocking_request.Unregister operation_id))));

  ignore
    (execute shard now
       (Local_request.List (List_request.Push { key = "queue"; side = Right; values = [ "ready" ]; mode = Create })));
  let ready_id = ok (Operation_id.of_int64 2L) in
  let ready_registration =
    execute shard now (Local_request.Blocking (Blocking_request.Register { operation = ready_id; targets }))
  in
  assert (outcome ready_registration = Blocking.Registered Blocking.Ready);

  ignore
    (execute shard now
       (Local_request.List (List_request.Push { key = "reserved"; side = Right; values = [ "first"; "second" ]; mode = Create })));
  ignore (execute shard now (Local_request.Key (Key_request.Expire_at { key = "reserved"; deadline = instant 100L })));
  let reservation_id = ok (Operation_id.of_int64 3L) in
  let reserve =
    execute shard now
      (Local_request.List (List_request.Reserve_pop { operation = reservation_id; key = "reserved"; side = Left }))
  in
  assert (outcome reserve = List_request.Reserved "first");
  let repeated =
    execute shard now
      (Local_request.List (List_request.Reserve_pop { operation = reservation_id; key = "reserved"; side = Left }))
  in
  assert (outcome repeated = List_request.Already_reserved "first");
  let rollback =
    execute shard (instant 50L)
      (Local_request.List (List_request.Rollback_pop { operation = reservation_id; key = "reserved" }))
  in
  assert (outcome rollback = List_request.Resolved);
  let restored =
    execute shard (instant 50L) (Local_request.List (List_request.Range { key = "reserved"; start = 0; stop = -1 }))
  in
  assert (outcome restored = [ "first"; "second" ]);
  let ttl = execute shard (instant 50L) (Local_request.Key (Key_request.Ttl "reserved")) in
  (match outcome ttl with
  | Expiry.Expires_in span -> assert (Time.Span.to_ms span = 50L)
  | _ -> failwith "reservation rollback lost TTL");

  let first_reservation = ok (Operation_id.of_int64 4L) in
  let second_reservation = ok (Operation_id.of_int64 5L) in
  assert (
    outcome
      (execute shard (instant 50L)
         (Local_request.List (List_request.Reserve_pop { operation = first_reservation; key = "reserved"; side = Left })))
    = List_request.Reserved "first");
  assert (
    outcome
      (execute shard (instant 50L)
         (Local_request.List (List_request.Reserve_pop { operation = second_reservation; key = "reserved"; side = Left })))
    = List_request.Reservation_conflict);
  assert (
    outcome
      (execute shard (instant 50L)
         (Local_request.List (List_request.Commit_pop { operation = first_reservation; key = "reserved" })))
    = List_request.Resolved);

  ignore
    (execute shard now
       (Local_request.List (List_request.Push { key = "expiring-reservation"; side = Right; values = [ "old" ]; mode = Create })));
  ignore
    (execute shard now (Local_request.Key (Key_request.Expire_at { key = "expiring-reservation"; deadline = instant 10L })));
  let expired_id = ok (Operation_id.of_int64 6L) in
  ignore
    (execute shard now
       (Local_request.List (List_request.Reserve_pop { operation = expired_id; key = "expiring-reservation"; side = Left })));
  ignore
    (execute shard (instant 5L)
       (Local_request.List
          (List_request.Push { key = "expiring-reservation"; side = Right; values = [ "replacement" ]; mode = Create })));
  assert (
    outcome
      (execute shard (instant 10L)
         (Local_request.List (List_request.Rollback_pop { operation = expired_id; key = "expiring-reservation" })))
    = List_request.Resolved);
  assert (
    outcome
      (execute shard (instant 10L)
         (Local_request.List (List_request.Range { key = "expiring-reservation"; start = 0; stop = -1 })))
    = [ "replacement" ]);

  let router = ok (Router.create ~shard_count:2) in
  let first_shard, second_shard =
    match Router.shard_ids router with
    | [ first; second ] -> (ok (Shard.create ~router ~id:first), ok (Shard.create ~router ~id:second))
    | _ -> failwith "expected two shards"
  in
  let first_id = Shard.id first_shard in
  let second_id = Shard.id second_shard in
  let first_key = key_for router first_id "first-" in
  let second_key = key_for router second_id "second-" in
  let cross_operation = ok (Blocking.pop ~keys:[ first_key; second_key; first_key ] ~side:Left) in
  let first_targets = Blocking.targets_for_shard router first_id cross_operation in
  let second_targets = Blocking.targets_for_shard router second_id cross_operation in
  assert (List.length first_targets = 1);
  assert (Blocking.rank (List.hd first_targets) = 0);
  assert (List.length second_targets = 1);
  assert (Blocking.rank (List.hd second_targets) = 1);
  ignore
    (execute first_shard now
       (Local_request.String
          (String_request.Set { key = first_key; value = "wrong-type"; condition = Always; expiry = Persistent })));
  ignore
    (execute second_shard now
       (Local_request.List (List_request.Push { key = second_key; side = Right; values = [ "available" ]; mode = Create })));
  let first_probe = outcome (execute first_shard now (Local_request.Blocking (Blocking_request.Probe first_targets))) in
  let second_probe = outcome (execute second_shard now (Local_request.Blocking (Blocking_request.Probe second_targets))) in
  (match Blocking.earliest [ first_probe; second_probe ] with
  | Blocking.Invalid_type { target; _ } -> assert (Blocking.rank target = 0)
  | _ -> failwith "global key priority was not preserved");

  let waiting_key = key_for router first_id "waiting-" in
  let waiting_operation = ok (Blocking.pop ~keys:[ waiting_key ] ~side:Left) in
  let waiting_targets = Blocking.targets_for_shard router first_id waiting_operation in
  let waiting_id = ok (Operation_id.of_int64 7L) in
  assert (outcome (execute first_shard now (Local_request.Blocking (Blocking_request.Probe waiting_targets))) = Blocking.Blocked);
  ignore
    (execute first_shard now
       (Local_request.List (List_request.Push { key = waiting_key; side = Right; values = [ "arrived" ]; mode = Create })));
  assert (
    outcome
      (execute first_shard now
         (Local_request.Blocking (Blocking_request.Register { operation = waiting_id; targets = waiting_targets })))
    = Blocking.Registered Blocking.Ready)
