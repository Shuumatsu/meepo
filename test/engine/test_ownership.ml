module Expiry = Meepo_engine.Expiry
module Local_request = Meepo_engine.Local_request
module Router = Meepo_engine.Router
module Shard = Meepo_engine.Shard
module Shard_id = Meepo_engine.Shard_id
module String_request = Meepo_engine.String_request
module Time = Meepo_engine.Time

let ok = function Ok value -> value | Error _ -> failwith "expected Ok"
let instant value = ok (Time.Instant.of_monotonic_ms value)

let key_for router shard =
  let rec search index =
    let key = "key-" ^ string_of_int index in
    if Shard_id.equal (Router.route router key) shard then key else search (index + 1)
  in
  search 0

let set key = Local_request.String (String_request.Set { key; value = "value"; condition = Always; expiry = Expiry.Persistent })

let () =
  let router = ok (Router.create ~shard_count:2) in
  let first, second =
    match Router.shard_ids router with [ first; second ] -> (first, second) | _ -> failwith "expected two shards"
  in
  let shard = ok (Shard.create ~router ~id:first) in
  let foreign_key = key_for router second in
  (match Shard.execute shard ~now:(instant 0L) (set foreign_key) with
  | Rejected (Key_owned_by_other_shard { owner; _ }) -> assert (Shard_id.equal owner second)
  | _ -> failwith "foreign key was accepted");

  let local_key = key_for router first in
  (match Shard.execute shard ~now:(instant 0L) (set local_key) with
  | Executed { outcome = Ok String_request.Applied; _ } -> ()
  | _ -> failwith "local key was rejected");

  let rejected_from_other_domain =
    Domain.spawn (fun () ->
        match Shard.execute shard ~now:(instant 0L) (set local_key) with
        | Rejected Shard.Called_from_non_owner_domain -> true
        | _ -> false)
    |> Domain.join
  in
  assert rejected_from_other_domain
