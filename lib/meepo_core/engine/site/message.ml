type request =
  | Execute of Operation.t list
  | Pop_front_or_wait of string
  | Admit of { key : Vll.Sort_key.t; operations : Operation.t list }
  | Advance of { registration : Vll.Registration_id.t; key : Vll.Sort_key.t }
  | Proceed of Vll.Registration_id.t
  | Depart of Vll.Registration_id.t
  | Cancel of Shard.Waiter_id.t

type grant = { registration : Vll.Registration_id.t; key : Vll.Sort_key.t; reads : Operation.outcome list option }
type decision = Granted of grant | Queued of Vll.Registration_id.t
type verdict = { key : Vll.Sort_key.t; watermark : Vll.Sort_key.t; decision : decision }
type pop = Popped of (string, Operation.wrong_type) result | Enqueued of Shard.Waiter_id.t

type report =
  | Executed of Operation.outcome list
  | Pop of pop
  | Verdict of verdict
  | Granted of grant
  | Cancelled
  | Handed_off of string

type t = Request of { unit : Unit_address.t; request : request } | Report of { unit : Unit_address.t; report : report }

module Kind = struct
  type t =
    | Execute
    | Pop_front_or_wait
    | Admit
    | Advance
    | Proceed
    | Depart
    | Cancel
    | Executed
    | Pop
    | Verdict_granted
    | Verdict_queued
    | Granted
    | Cancelled
    | Handed_off
end

let request_kind : request -> Kind.t = function
  | Execute _ -> Execute
  | Pop_front_or_wait _ -> Pop_front_or_wait
  | Admit _ -> Admit
  | Advance _ -> Advance
  | Proceed _ -> Proceed
  | Depart _ -> Depart
  | Cancel _ -> Cancel

let report_kind : report -> Kind.t = function
  | Executed _ -> Executed
  | Pop _ -> Pop
  | Verdict { decision = Granted _; _ } -> Verdict_granted
  | Verdict { decision = Queued _; _ } -> Verdict_queued
  | Granted _ -> Granted
  | Cancelled -> Cancelled
  | Handed_off _ -> Handed_off

let kind = function Request { request; _ } -> request_kind request | Report { report; _ } -> report_kind report
