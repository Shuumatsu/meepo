module Access = Meepo_engine.Access
module Access_plan = Meepo_runtime.Access_plan
module Router = Meepo_engine.Router
module Shard_id = Meepo_engine.Shard_id

let ok = function Ok value -> value | Error _ -> failwith "expected Ok"

let () =
  let router = ok (Router.create ~shard_count:4) in
  let plan =
    Access_plan.create router
      [
        { Access.key = "alpha"; mode = Read };
        { Access.key = "beta"; mode = Read };
        { Access.key = "alpha"; mode = Write };
        { Access.key = "alpha"; mode = Read };
      ]
  in
  let occurrences = Access_plan.occurrences plan in
  assert (List.length occurrences = 4);
  assert (List.map (fun (item : Access_plan.occurrence) -> item.position) occurrences = [ 0; 1; 2; 3 ]);
  let alpha_shard = Router.route router "alpha" in
  let alpha_access = Option.get (Access_plan.for_shard plan alpha_shard) in
  let alpha = List.find (fun (access : Access.t) -> String.equal access.key "alpha") alpha_access.accesses in
  assert (alpha.mode = Access.Write);
  assert (
    List.for_all
      (fun (participant : Access_plan.shard_access) ->
        let keys = List.map (fun (access : Access.t) -> access.key) participant.accesses in
        keys = List.sort String.compare keys)
      (List.filter_map (Access_plan.for_shard plan) (Access_plan.participants plan)));
  let participants = Access_plan.participants plan in
  assert (participants = List.sort Shard_id.compare participants);
  let single = Access_plan.create router [ { Access.key = "same"; mode = Read }; { Access.key = "same"; mode = Write } ] in
  assert (Access_plan.is_single_shard single)
