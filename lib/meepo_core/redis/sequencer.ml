type t = {
  engine : Engine.t;
  wake : unit -> unit;
  assembler : Wire.Assembler.t;
  mutable session : Session.t;
  mutable pending : Pending.t option;
  mutable half_closed : bool;
}

type step = Replied of Wire.Response.t | Awaiting | Exhausted
type cancellation = Pending.cancellation = Issued | Ignored
type completion = Pending.completion = Completed of Wire.Response.t | Dropped

let create ~engine ~wake ~client_id ~transaction_queue ~unprocessed_input_limit =
  {
    engine;
    wake;
    assembler = Wire.Assembler.create ~unprocessed_limit:unprocessed_input_limit;
    session = Session.create ~client_id transaction_queue;
    pending = None;
    half_closed = false;
  }

let stash sequencer input = Wire.Assembler.stash sequencer.assembler input

let cancel sequencer pending cancel_for =
  let cancelled, cancellation = cancel_for pending in
  sequencer.pending <- Some cancelled;
  cancellation

let handle sequencer frame =
  let session, (handled : Dispatch.handled) =
    Dispatch.handle_request frame sequencer.session ~engine:sequencer.engine ~wake:sequencer.wake
  in
  sequencer.session <- session;
  match handled with
  | Replied response -> Replied response
  | Awaiting pending ->
      sequencer.pending <- Some pending;
      if sequencer.half_closed then ignore (cancel sequencer pending Pending.cancel_for_peer_close : cancellation);
      Awaiting

let step sequencer =
  if Option.is_some sequencer.pending then
    invalid_arg "Sequencer.step: a pending unit completes before the next frame is handled";
  Result.map (Option.fold ~none:Exhausted ~some:(handle sequencer)) (Wire.Assembler.next sequencer.assembler)

let pending sequencer =
  match sequencer.pending with Some pending -> pending | None -> invalid_arg "Sequencer: no unit is pending"

let poll_reply sequencer =
  let completion = Pending.poll_reply (pending sequencer) in
  if Option.is_some completion then sequencer.pending <- None;
  completion

let expire sequencer = cancel sequencer (pending sequencer) Pending.expire

let half_close sequencer =
  sequencer.half_closed <- true;
  match sequencer.pending with None -> Ignored | Some pending -> cancel sequencer pending Pending.cancel_for_peer_close

let is_half_closed sequencer = sequencer.half_closed
let waits_for_other_connections sequencer = Option.fold ~none:false ~some:Pending.waits_for_other_connections sequencer.pending
let wait_timeout sequencer = Option.bind sequencer.pending Pending.wait_timeout

let abandon sequencer =
  Option.iter Pending.abandon sequencer.pending;
  sequencer.pending <- None
