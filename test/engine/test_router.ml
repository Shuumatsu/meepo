module Router = Meepo_engine.Router
module Shard_id = Meepo_engine.Shard_id

let ok = function Ok value -> value | Error _ -> failwith "expected Ok"

let () =
  assert (Router.create ~shard_count:0 = Error (Router.Invalid_shard_count 0));
  assert (Router.create ~shard_count:(-1) = Error (Router.Invalid_shard_count (-1)));

  let router = ok (Router.create ~shard_count:4) in
  let shards = Router.shard_ids router in
  assert (List.length shards = 4);
  assert (List.map Shard_id.to_int shards = [ 0; 1; 2; 3 ]);
  assert (List.for_all (Router.contains router) shards);

  let route key = Shard_id.to_int (Router.route router key) in
  assert (route "" = 1);
  assert (route "a" = 0);
  assert (route "hello" = 3);
  assert (route "queue" = 0);
  assert (route "text" = 2);
  assert (route "hello" = route "hello");

  let single = ok (Router.create ~shard_count:1) in
  assert (List.for_all (fun key -> Shard_id.to_int (Router.route single key) = 0) [ ""; "a"; "hello" ])
