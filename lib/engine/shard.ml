type t = { router : Router.t; id : Shard_id.t; owner : Domain.id; store : Store.t; waits : Wait_registry.t }
type create_error = Unknown_shard of Shard_id.t
type rejection = Called_from_non_owner_domain | Key_owned_by_other_shard of { key : string; owner : Shard_id.t }
type 'a execution = { outcome : ('a, Error.t) result; notifications : Blocking.notification list }
type 'a response = Rejected of rejection | Executed of 'a execution

let create ~router ~id =
  if not (Router.contains router id) then Error (Unknown_shard id)
  else Ok { router; id; owner = Domain.self (); store = Store.create (); waits = Wait_registry.create () }

let id shard = shard.id

let routing_rejection shard request =
  Local_request.accesses request
  |> List.find_map (fun (access : Access_plan.access) ->
      let owner = Router.route shard.router access.Access_plan.key in
      if Shard_id.equal owner shard.id then None else Some (Key_owned_by_other_shard { key = access.key; owner }))

let execute shard request =
  if Domain.self () <> shard.owner then Rejected Called_from_non_owner_domain
  else
    match routing_rejection shard request with
    | Some rejection -> Rejected rejection
    | None ->
        let execution = Local_executor.execute ~store:shard.store ~waits:shard.waits request in
        let notifications =
          match execution.changed_key with
          | None -> []
          | Some key -> Wait_registry.notify_changed shard.waits ~store:shard.store ~shard:shard.id key
        in
        Executed { outcome = execution.outcome; notifications }
