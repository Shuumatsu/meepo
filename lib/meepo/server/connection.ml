module Redis = Meepo_core.Redis
module Sequencer = Redis.Sequencer

type ending = Peer_closed | Rejected of Redis.Wire.Assembly_error.t | Receive_failed of exn | Send_failed of exn
type hold = Flush_before_parking | Hold_until_completion
type pause = Yield | No_room
type progress = Input_exhausted | Unit_pending | Paused of pause
type wake = Finished of Sequencer.completion | Expired | Became_waiter | Received of Receiver.received

type 'clock reader = {
  sequencer : Sequencer.t;
  receiver : Receiver.t;
  outbox : Outbox.t;
  changed : Eio.Condition.t;
  clock : 'clock Eio.Time.Mono.t;
  frames_before_yield : int;
}

let park_until reader ~hold ~deadline ready =
  let await_change () =
    match deadline with
    | None ->
        Eio.Condition.await_no_mutex reader.changed;
        true
    | Some deadline ->
        Mtime.is_earlier (Eio.Time.Mono.now reader.clock) ~than:deadline
        && Eio.Fiber.first
             (fun () ->
               Eio.Condition.await_no_mutex reader.changed;
               true)
             (fun () ->
               Eio.Time.Mono.sleep_until reader.clock deadline;
               false)
  in
  let rec wait () = match ready () with Some _ as ready -> ready | None -> if await_change () then wait () else None in
  match ready () with
  | Some _ as ready -> ready
  | None ->
      if hold = Flush_before_parking then Outbox.flush reader.outbox;
      if await_change () then wait () else None

let rec park reader ~hold ready =
  match park_until reader ~hold ~deadline:None ready with Some value -> value | None -> park reader ~hold ready

let handle_frames reader =
  let rec handle ~frames_left =
    match Sequencer.step reader.sequencer with
    | Error error -> Error error
    | Ok Exhausted -> Ok Input_exhausted
    | Ok Awaiting -> Ok Unit_pending
    | Ok (Replied response) ->
        Outbox.reply reader.outbox response;
        if not (Outbox.has_room reader.outbox) then Ok (Paused No_room)
        else if frames_left = 1 then Ok (Paused Yield)
        else handle ~frames_left:(frames_left - 1)
  in
  handle ~frames_left:reader.frames_before_yield

let feed reader input = Result.bind (Sequencer.stash reader.sequencer input) (fun () -> handle_frames reader)

let receive reader =
  if Sequencer.is_half_closed reader.sequencer then Error Peer_closed
  else begin
    Receiver.demand reader.receiver;
    match park reader ~hold:Flush_before_parking (fun () -> Receiver.take reader.receiver) with
    | Bytes chunk -> Ok chunk
    | End_of_input -> Error Peer_closed
    | Failed failure -> Error (Receive_failed failure)
  end

let deadline_from now (timeout : Redis.Command.Blocking_timeout.t) =
  match timeout with
  | Forever -> None
  | After { nanoseconds } -> Mtime.add_span now (Mtime.Span.of_uint64_ns (Int64.of_int nanoseconds))

let wait_for_reply reader =
  let rec wait deadline =
    let as_waiter = Sequencer.waits_for_other_connections reader.sequencer in
    let receiving = as_waiter && not (Sequencer.is_half_closed reader.sequencer) in
    if receiving then Receiver.demand reader.receiver;
    let ready () =
      match Sequencer.poll_reply reader.sequencer with
      | Some completion -> Some (Finished completion)
      | None ->
          if (not as_waiter) && Sequencer.waits_for_other_connections reader.sequencer then Some Became_waiter
          else if receiving then Option.map (fun received -> Received received) (Receiver.take reader.receiver)
          else None
    in
    let hold = if as_waiter then Flush_before_parking else Hold_until_completion in
    match Option.value ~default:Expired (park_until reader ~hold ~deadline ready) with
    | Finished (Completed response) ->
        Outbox.reply reader.outbox response;
        Ok ()
    | Finished Dropped -> Error Peer_closed
    | Became_waiter -> wait deadline
    | Expired ->
        ignore (Sequencer.expire reader.sequencer : Sequencer.cancellation);
        wait None
    | Received (Bytes chunk) -> (
        match Sequencer.stash reader.sequencer chunk with Ok () -> wait deadline | Error error -> Error (Rejected error))
    | Received End_of_input -> (
        match Sequencer.half_close reader.sequencer with Issued -> wait None | Ignored -> wait deadline)
    | Received (Failed failure) -> Error (Receive_failed failure)
  in
  wait (Option.bind (Sequencer.wait_timeout reader.sequencer) (deadline_from (Eio.Time.Mono.now reader.clock)))

let rec read reader =
  Outbox.wait_for_room reader.outbox;
  match receive reader with Error ending -> ending | Ok chunk -> continue reader (feed reader chunk)

and continue reader = function
  | Error error -> Rejected error
  | Ok Input_exhausted -> read reader
  | Ok (Paused No_room) -> resume reader
  | Ok (Paused Yield) ->
      Outbox.flush reader.outbox;
      Eio.Fiber.yield ();
      resume reader
  | Ok Unit_pending -> ( match wait_for_reply reader with Ok () -> resume reader | Error ending -> ending)

and resume reader =
  Outbox.wait_for_room reader.outbox;
  continue reader (handle_frames reader)

let rec write_responses flow outbox =
  match Outbox.next_to_send outbox with
  | None -> Ok ()
  | Some chunk -> (
      match Eio.Flow.write flow [ Cstruct.of_string chunk ] with
      | () ->
          Outbox.confirm_sent outbox ~bytes:(String.length chunk);
          write_responses flow outbox
      | exception (Eio.Io _ as failure) -> Error failure)

let serve flow ~engine ~clock ~client_id ~(limits : Config.connection_limits) ~core_output =
  let outbox = Outbox.create limits.output ~core:core_output in
  let changed = Eio.Condition.create () in
  let sequencer =
    Sequencer.create ~engine
      ~wake:(fun () -> Eio.Condition.broadcast changed)
      ~client_id ~transaction_queue:limits.transaction_queue ~unprocessed_input_limit:limits.unprocessed_input_limit
  in
  let drained, mark_drained = Eio.Promise.create () in
  let read_then_drain () =
    let ending =
      Eio.Switch.run @@ fun sw ->
      let receiver = Receiver.start ~sw flow ~chunk_size:limits.receive_chunk_size ~arrival:changed in
      read { sequencer; receiver; outbox; changed; clock; frames_before_yield = limits.max_frames_before_yield }
    in
    (match ending with
    | Peer_closed -> Outbox.finish_reading outbox
    | Rejected error ->
        Outbox.reply outbox (Simple_error (Redis.Wire.Assembly_error.reply error));
        Outbox.finish_reading outbox
    | Receive_failed _ | Send_failed _ -> ());
    (match ending with Peer_closed | Rejected _ -> Eio.Promise.await drained | Receive_failed _ | Send_failed _ -> ());
    ending
  in
  let write () =
    match write_responses flow outbox with
    | Error failure -> Send_failed failure
    | Ok () ->
        Eio.Promise.resolve mark_drained ();
        Eio.Fiber.await_cancel ()
  in
  Fun.protect
    ~finally:(fun () ->
      Sequencer.abandon sequencer;
      Outbox.discard outbox)
    (fun () -> Eio.Fiber.first read_then_drain write)

let pp_ending formatter = function
  | Peer_closed -> Format.pp_print_string formatter "the peer closed the connection"
  | Rejected error -> Format.fprintf formatter "the request was rejected: %s" (Redis.Wire.Assembly_error.message error)
  | Receive_failed failure -> Format.fprintf formatter "receiving failed: %a" Eio.Exn.pp failure
  | Send_failed failure -> Format.fprintf formatter "sending failed: %a" Eio.Exn.pp failure
