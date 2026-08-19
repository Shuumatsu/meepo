type t = { router : Router.t; id : Shard_id.t; owner : Domain.id; keyspace : Keyspace.t; waits : Wait_registry.t }
type create_error = Unknown_shard of Shard_id.t
type rejection = Called_from_non_owner_domain | Key_owned_by_other_shard of { key : string; owner : Shard_id.t }
type 'a execution = { outcome : ('a, Error.t) result; notifications : Blocking.notification list }
type 'a response = Rejected of rejection | Executed of 'a execution

let create ~router ~id =
  if not (Router.contains router id) then Error (Unknown_shard id)
  else Ok { router; id; owner = Domain.self (); keyspace = Keyspace.create (); waits = Wait_registry.create () }

let id shard = shard.id
let owner_rejection shard = if Domain.self () = shard.owner then None else Some Called_from_non_owner_domain

let routing_rejection shard request =
  Local_request.accesses request
  |> List.find_map (fun (access : Access_plan.access) ->
      let owner = Router.route shard.router access.Access_plan.key in
      if Shard_id.equal owner shard.id then None else Some (Key_owned_by_other_shard { key = access.key; owner }))

let execute shard ~now request =
  match owner_rejection shard with
  | Some rejection -> Rejected rejection
  | None -> (
      match routing_rejection shard request with
      | Some rejection -> Rejected rejection
      | None ->
          let execution = Local_executor.execute ~keyspace:shard.keyspace ~waits:shard.waits ~now request in
          let notifications =
            Wait_registry.notify_changed shard.waits ~keyspace:shard.keyspace ~now ~shard:shard.id execution.changed_keys
          in
          Executed { outcome = execution.outcome; notifications })

let next_expiry shard =
  match owner_rejection shard with Some rejection -> Error rejection | None -> Ok (Keyspace.next_expiry shard.keyspace)

let expire_due shard ~now ~limit =
  match owner_rejection shard with
  | Some rejection -> Error rejection
  | None -> Ok (Keyspace.expire_due shard.keyspace ~now ~limit:(max 0 limit))
