module Router = Meepo_engine.Router
module Shard_id = Meepo_engine.Shard_id
module Time = Meepo_engine.Time
module Operation_id = Meepo_engine.Operation_id

let ok = function Ok value -> value | Error _ -> failwith "expected Ok"

let () =
  assert (Router.create ~shard_count:0 = Error (Router.Invalid_shard_count 0));
  let router = ok (Router.create ~shard_count:4) in
  assert (Router.shard_count router = 4);
  assert (List.length (Router.shard_ids router) = 4);
  assert (Router.hash "" = 0xcbf29ce484222325L);
  assert (Router.hash "a" = 0xaf63dc4c8601ec8cL);
  assert (Router.hash "hello" = 0xa430d84680aabd0bL);
  let shard = Router.route router "stable-key" in
  assert (Router.contains router shard);
  assert (Shard_id.to_int shard >= 0);
  assert (Shard_id.to_int shard < 4);

  assert (Time.Span.of_ms (-1L) = Error Time.Negative);
  let now = ok (Time.Instant.of_monotonic_ms 100L) in
  let span = ok (Time.Span.of_ms 25L) in
  let deadline = ok (Time.Instant.add now span) in
  assert (Time.Instant.to_monotonic_ms deadline = 125L);
  assert (Option.map Time.Span.to_ms (Time.Instant.remaining ~now ~deadline) = Some 25L);
  assert (Time.Instant.remaining ~now:deadline ~deadline = None);
  assert (Operation_id.of_int64 (-1L) = Error Operation_id.Negative);
  assert (Operation_id.to_int64 (ok (Operation_id.of_int64 9L)) = 9L)
