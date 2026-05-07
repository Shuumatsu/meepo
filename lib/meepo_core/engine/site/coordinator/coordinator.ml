type phase =
  | Gathering of Gathering.t
  | Admitting of Admission_round.t
  | Pop_front_or_wait of { shard : Cores.Core_id.t; cancel_requested : bool }
  | Waiter of { shard : Cores.Core_id.t; id : Shard.Waiter_id.t; cancel_sent : bool }
  | Ready of Operation.outcome list

type pending = { wake : (unit -> unit) option; phase : phase }
type effects = { requests : (Cores.Core_id.t * Message.request) list; wakes : (unit -> unit) list }
type t = { here : Cores.Core_id.t; cores : int; units : pending Slots.t }

let create ~here ~cores = { here; cores; units = Slots.create () }
let unexpected what = invalid_arg ("Coordinator: " ^ what)
let none = { requests = []; wakes = [] }
let requesting requests = { requests; wakes = [] }
let waking pending = { requests = []; wakes = Option.to_list pending.wake }
let settle pending outcomes = ({ pending with phase = Ready outcomes }, waking pending)
let popped element = [ Operation.Popped element ]

let replies_due pending =
  match pending.phase with
  | Gathering gathering -> Gathering.missing gathering
  | Admitting round -> Admission_round.ungranted round
  | Pop_front_or_wait _ | Waiter _ -> 1
  | Ready _ -> 0

let gather pending gathering =
  if Gathering.missing gathering = 0 then settle pending (Gathering.reassemble gathering)
  else ({ pending with phase = Gathering gathering }, none)

let pass_lock_point pending round requests =
  if Admission_round.ungranted round = 0 then
    let gathering, released = Admission_round.lock round in
    let gathered, effects = gather pending gathering in
    (gathered, { effects with requests = requests @ released })
  else ({ pending with phase = Admitting round }, requesting requests)

let cancel pending =
  match pending.phase with
  | Pop_front_or_wait { shard; _ } -> ({ pending with phase = Pop_front_or_wait { shard; cancel_requested = true } }, none)
  | Waiter { shard; id; cancel_sent = false } ->
      ({ pending with phase = Waiter { shard; id; cancel_sent = true } }, requesting [ (shard, Message.Cancel id) ])
  | Waiter { cancel_sent = true; _ } | Gathering _ | Admitting _ | Ready _ -> (pending, none)

let receive pending clock ~from (report : Message.report) =
  match (pending.phase, report) with
  | Gathering gathering, Executed outcomes -> gather pending (Gathering.fill gathering ~from outcomes)
  | Admitting round, Verdict verdict ->
      let decided, requests = Admission_round.decide round clock ~from verdict in
      pass_lock_point pending decided requests
  | Admitting round, Granted grant -> pass_lock_point pending (Admission_round.grant round ~from grant) []
  | Pop_front_or_wait _, Pop (Popped element) -> settle pending (popped (Result.map Option.some element))
  | Pop_front_or_wait { shard; cancel_requested }, Pop (Enqueued id) ->
      let waiting = { pending with phase = Waiter { shard; id; cancel_sent = false } } in
      let waiter, cancelling = if cancel_requested then cancel waiting else (waiting, none) in
      (waiter, { cancelling with wakes = Option.to_list pending.wake })
  | Waiter _, Handed_off element -> settle pending (popped (Ok (Some element)))
  | Waiter { cancel_sent = true; _ }, Cancelled -> settle pending (popped (Ok None))
  | (Gathering _ | Admitting _ | Pop_front_or_wait _ | Waiter _ | Ready _), _ ->
      unexpected "a report reaches only a pending unit whose phase awaits it"

let transition coordinator address step =
  let ticket = Unit_address.ticket address in
  match Slots.find coordinator.units ticket with
  | None -> unexpected "a pending unit outlives its handle and its outstanding replies"
  | Some pending ->
      let next, result = step pending in
      if Option.is_none next.wake && replies_due next = 0 then ignore (Slots.remove coordinator.units ticket : pending option)
      else Slots.set coordinator.units ticket next;
      result

let attached coordinator address =
  match Slots.find coordinator.units (Unit_address.ticket address) with
  | Some { wake = Some _; phase } -> Some phase
  | Some { wake = None; _ } | None -> None

let insert coordinator observer ~wake phase =
  let ticket = Slots.insert_with coordinator.units (fun _ -> { wake = Some wake; phase }) in
  let address = Unit_address.create ~coordinator:coordinator.here ticket in
  Observer.pending observer address;
  address

let insert_unit coordinator clock observer operations ~wake =
  let split = Split.route operations ~cores:coordinator.cores in
  let phase, requests =
    match Split.shards split with
    | [ shard ] -> (Gathering (Gathering.awaiting_every_part split), [ (shard, Message.Execute operations) ])
    | _ ->
        let round, requests = Admission_round.start split (Clock.next clock) operations in
        (Admitting round, requests)
  in
  (insert coordinator observer ~wake phase, requesting requests)

let insert_pop_front_or_wait coordinator observer ~shard ~wake =
  insert coordinator observer ~wake (Pop_front_or_wait { shard; cancel_requested = false })

let request_pop_front_or_wait coordinator observer ~shard key ~wake =
  (insert_pop_front_or_wait coordinator observer ~shard ~wake, requesting [ (shard, Message.Pop_front_or_wait key) ])

let accept coordinator clock ~from address report =
  transition coordinator address (fun pending -> receive pending clock ~from report)

let poll coordinator address =
  transition coordinator address (fun pending ->
      match pending.phase with
      | Ready outcomes -> ({ pending with wake = None }, Some outcomes)
      | Gathering _ | Admitting _ | Pop_front_or_wait _ | Waiter _ -> (pending, None))

let is_attached coordinator address = Option.is_some (attached coordinator address)
let is_waiter coordinator address = match attached coordinator address with Some (Waiter _) -> true | Some _ | None -> false
let cancel_wait coordinator address = if is_attached coordinator address then transition coordinator address cancel else none

let abandon coordinator address =
  if is_attached coordinator address then transition coordinator address (fun pending -> cancel { pending with wake = None })
  else none

let is_empty coordinator = Slots.is_empty coordinator.units
