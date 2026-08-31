module Operation_id = Meepo_engine.Operation_id
module Shard_id = Meepo_engine.Shard_id

let ok = function Ok value -> value | Error _ -> failwith "expected Ok"

let () =
  assert (Operation_id.of_int64 (-1L) = Error Operation_id.Negative);
  assert (Operation_id.to_int64 (ok (Operation_id.of_int64 0L)) = 0L);
  assert (Operation_id.to_int64 (ok (Operation_id.of_int64 Int64.max_int)) = Int64.max_int);
  assert (Operation_id.equal (ok (Operation_id.of_int64 9L)) (ok (Operation_id.of_int64 9L)));
  assert (not (Operation_id.equal (ok (Operation_id.of_int64 9L)) (ok (Operation_id.of_int64 8L))));

  assert (Shard_id.of_int (-1) = None);
  assert (Option.map Shard_id.to_int (Shard_id.of_int 0) = Some 0);
  assert (Option.map Shard_id.to_int (Shard_id.of_int 7) = Some 7);
  let first = Option.get (Shard_id.of_int 1) in
  let second = Option.get (Shard_id.of_int 2) in
  assert (Shard_id.equal first first);
  assert (not (Shard_id.equal first second));
  assert (Shard_id.compare first second < 0);
  assert (Shard_id.compare second first > 0);
  assert (Shard_id.compare first first = 0)
