type work = Execute of Operation.t list | Pop of string | Part of Operation.t list
type registrant = { unit : Unit_address.t; work : work }
type t = { shard : Unit_address.t Shard.t; vll : registrant Vll.t }
type reports = (Unit_address.t * Message.report) list

let bucket_seed = 0x766c6c5f
let sweep_budget = 128
let unexpected what = invalid_arg ("Participant: " ^ what)
let create ~bucket_bits = { shard = Shard.create (); vll = Vll.create ~bucket_bits }
let bucket_hash key = Hashtbl.seeded_hash bucket_seed key

let accessing operation =
  (bucket_hash (Operation.key operation), if Operation.only_reads operation then Vll.Mode.Shared else Vll.Mode.Exclusive)

let popping key = (bucket_hash key, Vll.Mode.Exclusive)

let conflict participant accesses =
  if Vll.is_empty participant.vll then None
  else
    let access = Vll.access participant.vll (accesses ()) in
    if Vll.grants_at_tail participant.vll access then None else Some access

let admits participant operations = Option.is_none (conflict participant (fun () -> List.map accessing operations))
let admits_pop participant key = Option.is_none (conflict participant (fun () -> [ popping key ]))

let registration participant id =
  match Vll.find participant.vll id with Some found -> found | None -> unexpected "a registration departs once"

let execute participant observer unit operations : Operation.outcome list * reports =
  let outcomes, handoffs = Shard.run participant.shard operations in
  Observer.executed observer unit;
  let hand_off ({ waiter; element } : _ Shard.handoff) : Unit_address.t * Message.report =
    Observer.handed_off observer waiter;
    (waiter, Handed_off element)
  in
  (outcomes, List.map hand_off handoffs)

let run_locally participant observer operations = execute participant observer None operations

let run participant observer unit operations : reports =
  let outcomes, handed_off = execute participant observer (Some unit) operations in
  handed_off @ [ (unit, Executed outcomes) ]

let try_pop participant key =
  match Shard.pop_front participant.shard key with
  | Ok (Some element) -> Some (Ok element)
  | Error wrong_type -> Some (Error wrong_type)
  | Ok None -> None

let pop_locally participant observer key =
  let popped = try_pop participant key in
  if Option.is_some popped then Observer.popped observer None;
  popped

let wait participant observer unit key : reports =
  let id = Shard.wait participant.shard key unit in
  Observer.enqueued observer unit;
  [ (unit, Pop (Enqueued id)) ]

let pop participant observer unit key : reports =
  match try_pop participant key with
  | Some popped ->
      Observer.popped observer (Some unit);
      [ (unit, Pop (Popped popped)) ]
  | None -> wait participant observer unit key

let queue participant clock access registrant =
  let admitted =
    Vll.admit participant.vll ~proposal:(Clock.next clock) access registrant ~anchor_at_tail:(fun () ->
        unexpected "a single-shard unit queues at the tail, behind every registration")
  in
  if admitted.granted then unexpected "a unit queues behind the registrations it conflicts with"

let grant_part participant observer id : Message.grant * reports =
  let { Vll.key; payload = registrant; _ } = registration participant id in
  let operations =
    match registrant.work with Part operations -> operations | Execute _ | Pop _ -> unexpected "only parts report grants"
  in
  Observer.granted observer registrant.unit;
  if List.for_all Operation.only_reads operations then
    let reads, handed_off = execute participant observer (Some registrant.unit) operations in
    ({ registration = id; key; reads = Some reads }, handed_off)
  else ({ registration = id; key; reads = None }, [])

let depart_part participant observer id =
  match Vll.depart participant.vll id with
  | Error Vll.Not_outstanding -> unexpected "a part departs once"
  | Ok departed ->
      Observer.departed observer departed.payload.unit;
      departed

let cascade participant observer ?excluding granted : reports =
  let excluded id = Option.fold ~none:false ~some:(Vll.Registration_id.equal id) excluding in
  let leave id =
    match Vll.depart participant.vll id with
    | Error Vll.Not_outstanding -> unexpected "a granted registration is outstanding until it departs"
    | Ok departed -> Option.to_list departed.granted
  in
  let follow id : reports * Vll.Registration_id.t list =
    let { Vll.payload = registrant; _ } = registration participant id in
    match registrant.work with
    | Part _ ->
        let grant, handed_off = grant_part participant observer id in
        (handed_off @ [ (registrant.unit, Granted grant) ], [])
    | Execute operations ->
        let granted = leave id in
        (run participant observer registrant.unit operations, granted)
    | Pop key ->
        let granted = leave id in
        (pop participant observer registrant.unit key, granted)
  in
  let rec drain reported = function
    | [] -> List.rev reported
    | id :: rest when excluded id -> drain reported rest
    | id :: rest ->
        let reports, granted = follow id in
        drain (List.rev_append reports reported) (rest @ granted)
  in
  drain [] granted

let verdict participant clock observer unit id key : reports =
  let granted = match Vll.find participant.vll id with Some found -> found.granted | None -> false in
  let (decision : Message.decision), handed_off =
    if granted then
      let grant, handed_off = grant_part participant observer id in
      (Granted grant, handed_off)
    else (Queued id, [])
  in
  handed_off @ [ (unit, Verdict { key; watermark = Clock.watermark clock; decision }) ]

let admit participant clock observer unit proposal operations : reports =
  Clock.observe clock proposal;
  let access = Vll.access participant.vll (List.map accessing operations) in
  let registrant = { unit; work = Part operations } in
  let admitted = Vll.admit participant.vll ~proposal access registrant ~anchor_at_tail:(fun () -> Clock.next clock) in
  verdict participant clock observer unit admitted.id admitted.key

let advance participant clock observer id key : reports =
  Clock.observe clock key;
  let { Vll.payload = registrant; granted; _ } = registration participant id in
  if granted then Observer.departed observer registrant.unit;
  match Vll.advance participant.vll id key with
  | Error Vll.Not_outstanding -> unexpected "a part departs once"
  | Ok advanced ->
      let cascaded = cascade participant observer ~excluding:id (Option.to_list advanced.unblocked) in
      cascaded @ verdict participant clock observer registrant.unit id key

let proceed participant observer id : reports =
  let { Vll.payload = registrant; _ } = registration participant id in
  let operations =
    match registrant.work with Part operations -> operations | Execute _ | Pop _ -> unexpected "only parts proceed"
  in
  let outcomes, handed_off = execute participant observer (Some registrant.unit) operations in
  let departed = depart_part participant observer id in
  let cascaded = cascade participant observer (Option.to_list departed.granted) in
  handed_off @ ((registrant.unit, Executed outcomes) :: cascaded)

let depart participant observer id : reports =
  cascade participant observer (Option.to_list (depart_part participant observer id).granted)

let cancel participant observer unit id : reports =
  match Shard.cancel participant.shard id with
  | Some _ ->
      Observer.cancelled observer unit;
      [ (unit, Cancelled) ]
  | None ->
      Observer.cancel_missed observer unit;
      []

let serve participant clock observer unit (request : Message.request) : reports =
  match request with
  | Execute operations -> (
      match conflict participant (fun () -> List.map accessing operations) with
      | None -> run participant observer unit operations
      | Some access ->
          queue participant clock access { unit; work = Execute operations };
          [])
  | Pop_front_or_wait key -> (
      match conflict participant (fun () -> [ popping key ]) with
      | None -> pop participant observer unit key
      | Some access ->
          queue participant clock access { unit; work = Pop key };
          [])
  | Admit { key; operations } -> admit participant clock observer unit key operations
  | Advance { registration; key } -> advance participant clock observer registration key
  | Proceed registration -> proceed participant observer registration
  | Depart registration -> depart participant observer registration
  | Cancel id -> cancel participant observer unit id

let sweep participant observer = cascade participant observer (Vll.sweep participant.vll ~budget:sweep_budget)
let needs_sweep participant = Vll.needs_sweep participant.vll
let is_quiescent participant = (not (Shard.has_waiters participant.shard)) && Vll.is_empty participant.vll
let check_invariants participant = Vll.check_invariants participant.vll
