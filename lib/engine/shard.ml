module Store = Meepo_storage.Store

type t = { router : Router.t; id : Shard_id.t; owner : Domain.id; store : Store.t; waits : Wait_registry.t }
type create_error = Unknown_shard of Shard_id.t
type rejection = Called_from_non_owner_domain | Key_owned_by_other_shard of { key : string; owner : Shard_id.t }
type 'a execution = { outcome : ('a, Store.error) result; notifications : Blocking.notification list }
type 'a response = Rejected of rejection | Executed of 'a execution

let create ~router ~id =
  if not (Router.contains router id) then Error (Unknown_shard id)
  else Ok { router; id; owner = Domain.self (); store = Store.create (); waits = Wait_registry.create () }

let id shard = shard.id

let misrouted shard key =
  let owner = Router.route shard.router key in
  if Shard_id.equal owner shard.id then None else Some (Key_owned_by_other_shard { key; owner })

let guarded shard ~keys produce =
  if Domain.self () <> shard.owner then Rejected Called_from_non_owner_domain
  else match List.find_map (misrouted shard) keys with Some rejection -> Rejected rejection | None -> Executed (produce ())

let quiet outcome = { outcome = Ok outcome; notifications = [] }

let on_key shard key operate =
  guarded shard ~keys:[ key ] (fun () ->
      let ({ result; mutated } : _ Store.outcome) = operate shard.store in
      let notifications =
        if mutated then Wait_registry.notify_changed shard.waits ~store:shard.store ~shard:shard.id key else []
      in
      { outcome = result; notifications })

let get shard key = on_key shard key (fun store -> Store.get store key)
let set shard ~key ~value = on_key shard key (fun store -> Store.set store ~key ~value)
let delete shard key = on_key shard key (fun store -> Store.delete store key)
let push shard ~key ~values = on_key shard key (fun store -> Store.push store ~key ~values)
let pop shard key = on_key shard key (fun store -> Store.pop store key)

let register_wait shard ~operation ~key =
  guarded shard ~keys:[ key ] (fun () -> quiet (Wait_registry.register shard.waits ~store:shard.store ~operation ~key))

let rearm_wait shard operation =
  guarded shard ~keys:[] (fun () -> quiet (Wait_registry.rearm shard.waits ~store:shard.store operation))

let unregister_wait shard operation = guarded shard ~keys:[] (fun () -> quiet (Wait_registry.unregister shard.waits operation))
