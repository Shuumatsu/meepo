module Event = struct
  type kind = Executed | Granted | Departed | Popped | Enqueued | Handed_off | Cancelled | Cancel_missed | Pending
  type t = { shard : Cores.Core_id.t; unit : Unit_address.t option; kind : kind }
end

module Recorder = struct
  type t = Event.t Queue.t

  let create () = Queue.create ()

  let take recorder =
    let events = List.of_seq (Queue.to_seq recorder) in
    Queue.clear recorder;
    events
end

type t = { here : Cores.Core_id.t; recorder : Recorder.t option }

let create ~here recorder = { here; recorder }
let record observer unit kind = Option.iter (Queue.add { Event.shard = observer.here; unit; kind }) observer.recorder
let executed observer unit = record observer unit Executed
let granted observer unit = record observer (Some unit) Granted
let departed observer unit = record observer (Some unit) Departed
let popped observer unit = record observer unit Popped
let enqueued observer unit = record observer (Some unit) Enqueued
let handed_off observer waiter = record observer (Some waiter) Handed_off
let cancelled observer unit = record observer (Some unit) Cancelled
let cancel_missed observer unit = record observer (Some unit) Cancel_missed
let pending observer unit = record observer (Some unit) Pending
