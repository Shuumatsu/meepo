type received = Bytes of string | End_of_input | Failed of exn
type t = { mutable demanded : bool; mutable received : received option; demand : Eio.Condition.t; arrival : Eio.Condition.t }

let receive source buffer =
  match Eio.Flow.single_read source buffer with
  | length -> Bytes (Cstruct.to_string buffer ~len:length)
  | exception End_of_file -> End_of_input
  | exception (Eio.Io _ as failure) -> Failed failure

let start ~sw source ~chunk_size ~arrival =
  let receiver = { demanded = false; received = None; demand = Eio.Condition.create (); arrival } in
  let buffer = Cstruct.create chunk_size in
  let rec serve () =
    if receiver.demanded then begin
      let received = receive source buffer in
      receiver.received <- Some received;
      receiver.demanded <- false;
      Eio.Condition.broadcast receiver.arrival;
      match received with Bytes _ -> serve () | End_of_input | Failed _ -> `Stop_daemon
    end
    else begin
      Eio.Condition.await_no_mutex receiver.demand;
      serve ()
    end
  in
  Eio.Fiber.fork_daemon ~sw serve;
  receiver

let demand receiver =
  if (not receiver.demanded) && Option.is_none receiver.received then begin
    receiver.demanded <- true;
    Eio.Condition.broadcast receiver.demand
  end

let take receiver =
  match receiver.received with
  | Some (Bytes _) as bytes ->
      receiver.received <- None;
      bytes
  | (Some (End_of_input | Failed _) | None) as rest -> rest
