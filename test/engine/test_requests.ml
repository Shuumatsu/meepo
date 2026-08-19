module Error = Meepo_engine.Error
module Expiry = Meepo_engine.Expiry
module Key_request = Meepo_engine.Key_request
module List_request = Meepo_engine.List_request
module Local_request = Meepo_engine.Local_request
module Router = Meepo_engine.Router
module Shard = Meepo_engine.Shard
module String_request = Meepo_engine.String_request
module Time = Meepo_engine.Time
module Value_kind = Meepo_engine.Value_kind

let ok = function Ok value -> value | Error _ -> failwith "expected Ok"
let instant value = ok (Time.Instant.of_monotonic_ms value)

let execute : type response. Shard.t -> Time.Instant.t -> response Local_request.t -> (response, Error.t) Stdlib.result =
 fun shard now request ->
  match Shard.execute shard ~now request with
  | Rejected _ -> failwith "request rejected"
  | Executed execution ->
      assert (execution.notifications = []);
      execution.outcome

let string request = Local_request.String request
let list request = Local_request.List request
let key request = Local_request.Key request

let () =
  let router = ok (Router.create ~shard_count:1) in
  let shard_id = List.hd (Router.shard_ids router) in
  let shard = ok (Shard.create ~router ~id:shard_id) in
  let now = instant 0L in

  assert (
    execute shard now (string (String_request.Set { key = "text"; value = "hello"; condition = Always; expiry = Persistent }))
    = Ok String_request.Applied);
  assert (execute shard now (string (String_request.Get "text")) = Ok (Some "hello"));
  assert (
    execute shard now
      (string (String_request.Set { key = "text"; value = "ignored"; condition = If_absent; expiry = Persistent }))
    = Ok String_request.Skipped);
  assert (execute shard now (string (String_request.Append { key = "text"; suffix = "!" })) = Ok 6);

  assert (execute shard now (key (Key_request.Expire_at { key = "text"; deadline = instant 100L })) = Ok true);
  assert (execute shard (instant 50L) (string (String_request.Append { key = "text"; suffix = "?" })) = Ok 7);
  (match execute shard (instant 60L) (key (Key_request.Ttl "text")) with
  | Ok (Expiry.Expires_in span) -> assert (Time.Span.to_ms span = 40L)
  | _ -> failwith "expected expiring key");
  assert (execute shard (instant 100L) (string (String_request.Get "text")) = Ok None);

  assert (
    execute shard now (string (String_request.Set { key = "typed"; value = "value"; condition = Always; expiry = Persistent }))
    = Ok String_request.Applied);
  assert (
    execute shard now (list (List_request.Length "typed"))
    = Error (Error.Wrong_type { key = "typed"; expected = Value_kind.List; actual = String }));

  assert (
    execute shard now (list (List_request.Push { key = "items"; side = Right; values = [ "a"; "b" ]; mode = Create })) = Ok 2);
  assert (execute shard now (list (List_request.Range { key = "items"; start = 0; stop = -1 })) = Ok [ "a"; "b" ]);
  assert (execute shard now (list (List_request.Pop { key = "items"; side = Left })) = Ok (Some "a"));
  assert (execute shard now (list (List_request.Pop { key = "items"; side = Left })) = Ok (Some "b"));
  assert (execute shard now (key (Key_request.Exists "items")) = Ok false);

  ignore (execute shard now (list (List_request.Push { key = "source"; side = Right; values = [ "x"; "y" ]; mode = Create })));
  assert (
    execute shard now
      (list (List_request.Move_local { source = "source"; destination = "destination"; pop_side = Right; push_side = Left }))
    = Ok (Some "y"));
  assert (execute shard now (list (List_request.Range { key = "destination"; start = 0; stop = -1 })) = Ok [ "y" ]);

  assert (execute shard now (string (String_request.Incr_by { key = "counter"; increment = 3L })) = Ok 3L);
  assert (execute shard now (string (String_request.Get "counter")) = Ok (Some "3"));

  ignore
    (execute shard now
       (string
          (String_request.Set { key = "active-expiry"; value = "value"; condition = Always; expiry = Expires_at (instant 200L) })));
  assert (Shard.next_expiry shard = Ok (Some (instant 200L)));
  assert (Shard.expire_due shard ~now:(instant 200L) ~limit:10 = Ok 1);
  assert (execute shard (instant 200L) (key (Key_request.Exists "active-expiry")) = Ok false)
