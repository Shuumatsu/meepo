module Message = Message
module Core_id = Cores.Core_id

type t = {
  mailbox : Message.t Cores.mailbox;
  clock : Clock.t;
  observer : Observer.t;
  coordinator : Coordinator.t;
  shard : Unit_address.t Shard.t;
  vll : Participant.registrant Vll.t;
  sweep_needed : unit -> unit;
}

type submitted = Ready of Operation.outcome list | Pending of Unit_address.t
type outputs = { messages : (Core_id.t * Message.t) list; wakes : (unit -> unit) list }

let create ~(mailbox : Message.t Cores.mailbox) ~physical_clock ~bucket_bits ~recorder ~sweep_needed =
  {
    mailbox;
    clock = Clock.create ~here:mailbox.core ~cores:mailbox.cores ~physical:physical_clock;
    observer = Observer.create ~here:mailbox.core recorder;
    coordinator = Coordinator.create ~here:mailbox.core ~cores:mailbox.cores;
    shard = Shard.create ();
    vll = Vll.create ~bucket_bits;
    sweep_needed;
  }

let participant site = Participant.on_shard site.shard site.vll

let silent = { messages = []; wakes = [] }

let reporting (reports : Participant.reports) =
  let to_coordinator (unit, report) = (Unit_address.coordinator unit, Message.Report { unit; report }) in
  { messages = List.map to_coordinator reports; wakes = [] }

let following unit (effects : Coordinator.effects) =
  let to_shard (shard, request) = (shard, Message.Request { unit; request }) in
  { messages = List.map to_shard effects.requests; wakes = effects.wakes }

let handle site ~from (message : Message.t) =
  match message with
  | Request { unit; request } -> reporting (Participant.serve (participant site) site.clock site.observer unit request)
  | Report { unit; report } -> following unit (Coordinator.accept site.coordinator site.clock ~from unit report)

let enter site step =
  let here = site.mailbox.core in
  let deliveries = Queue.create () in
  let post (to_, message) = if Core_id.equal to_ here then Queue.add message deliveries else site.mailbox.send to_ message in
  let rec settle wakes (outputs : outputs) =
    List.iter post outputs.messages;
    let wakes = List.rev_append outputs.wakes wakes in
    match Queue.take_opt deliveries with
    | None -> List.rev wakes
    | Some message -> settle wakes (handle site ~from:here message)
  in
  let result, outputs = step () in
  let wakes = settle [] outputs in
  let sweep_due = Participant.needs_sweep (participant site) in
  List.iter (fun wake -> wake ()) wakes;
  if sweep_due then site.sweep_needed ();
  result

let on_this_shard site shard = Core_id.equal shard site.mailbox.core
let shard_of site key = Routing.shard_of key ~cores:site.mailbox.cores

let admits_locally site operations =
  List.for_all (fun operation -> on_this_shard site (shard_of site (Operation.key operation))) operations
  && Participant.admits (participant site) operations

let submit site operations ~wake =
  enter site (fun () ->
      if admits_locally site operations then
        let outcomes, reports = Participant.run_locally (participant site) site.observer operations in
        (Ready outcomes, reporting reports)
      else
        let unit, effects = Coordinator.insert_unit site.coordinator site.clock site.observer operations ~wake in
        (Pending unit, following unit effects))

let pop_front_or_wait site key ~wake =
  enter site (fun () ->
      let shard = shard_of site key in
      if on_this_shard site shard && Participant.admits_pop (participant site) key then
        match Participant.pop_locally (participant site) site.observer key with
        | Some popped -> (Ready [ Popped (Result.map Option.some popped) ], silent)
        | None ->
            let unit = Coordinator.insert_pop_front_or_wait site.coordinator site.observer ~shard ~wake in
            (Pending unit, reporting (Participant.wait (participant site) site.observer unit key))
      else
        let unit, effects = Coordinator.request_pop_front_or_wait site.coordinator site.observer ~shard key ~wake in
        (Pending unit, following unit effects))

let poll site unit = Coordinator.poll site.coordinator unit
let is_attached site unit = Coordinator.is_attached site.coordinator unit
let is_waiter site unit = Coordinator.is_waiter site.coordinator unit
let cancel_wait site unit = enter site (fun () -> ((), following unit (Coordinator.cancel_wait site.coordinator unit)))
let abandon site unit = enter site (fun () -> ((), following unit (Coordinator.abandon site.coordinator unit)))
let receive site ~from message = enter site (fun () -> ((), handle site ~from message))
let sweep site = enter site (fun () -> ((), reporting (Participant.sweep (participant site) site.observer)))
let needs_sweep site = Participant.needs_sweep (participant site)
let is_quiescent site = Coordinator.is_empty site.coordinator && Participant.is_quiescent (participant site)
let check_invariants site = Participant.check_invariants (participant site)
