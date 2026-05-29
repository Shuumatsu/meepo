type wrong_type = Operation.wrong_type = Wrong_type

module Unit = Unit
module Unit_tag = Unit_address
module Message = Site.Message
module Event = Observer.Event
module Recorder = Observer.Recorder

type t = Site.t

module Handle = struct
  type 'a t = { site : Site.t; unit : Unit_address.t; decode : Operation.outcome list -> 'a }

  let poll handle =
    if not (Site.is_attached handle.site handle.unit) then
      invalid_arg "Engine.Handle.poll: the handle has given its result or was abandoned";
    Option.map handle.decode (Site.poll handle.site handle.unit)

  let is_waiter handle = Site.is_waiter handle.site handle.unit
  let cancel_wait handle = Site.cancel_wait handle.site handle.unit
  let abandon handle = Site.abandon handle.site handle.unit
end

type 'a submitted = Ready of 'a | Pending of 'a Handle.t

let on_core ~mailbox ~physical_clock ~bucket_bits ?recorder ?(sweep_needed = ignore) () =
  Site.create ~mailbox ~physical_clock ~bucket_bits ~recorder ~sweep_needed

let single_core ?recorder () =
  let alone what = invalid_arg ("Engine.single_core: a single core never " ^ what) in
  let mailbox = { Cores.core = Cores.Core_id.of_int 0; cores = 1; send = (fun _ _ -> alone "sends to a peer") } in
  on_core ~mailbox ~physical_clock:(fun () -> alone "takes a sort key") ~bucket_bits:0 ?recorder ()

let submitted site decode : Site.submitted -> _ submitted = function
  | Ready outcomes -> Ready (decode outcomes)
  | Pending unit -> Pending { site; unit; decode }

let submit engine ~wake unit = submitted engine (Unit.decode unit) (Site.submit engine ~keys:(Unit.keys unit) (Unit.operations unit) ~wake)

let pop_front_or_wait engine ~wake key =
  let popped : Operation.outcome list -> _ = function
    | [ Popped element ] -> element
    | _ -> invalid_arg "Engine.pop_front_or_wait: a blocking pop has exactly one outcome"
  in
  submitted engine popped (Site.pop_front_or_wait engine key ~wake)

let receive = Site.receive
let sweep = Site.sweep
let needs_sweep = Site.needs_sweep
let is_quiescent = Site.is_quiescent
let check_invariants = Site.check_invariants
let shard_of = Routing.shard_of
