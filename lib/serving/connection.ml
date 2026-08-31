let forever () = fst (Eio.Promise.create ())

let read_loop ~config ~decoder ~handler ~session flow =
  let state = decoder.Decoder.create () in
  let chunk = Cstruct.create config.Config.read_chunk_bytes in
  let rec fill () =
    let length = Eio.Flow.single_read flow chunk in
    decoder.Decoder.feed state (Cstruct.sub chunk 0 length);
    drain ()
  and drain () =
    match decoder.Decoder.next state with
    | Ok (Some frame) ->
        handler.Handler.handle session frame;
        drain ()
    | Ok None -> fill ()
    | Error error ->
        handler.Handler.decode_error session error;
        Disconnect.Decode_failed
  in
  fill ()

let run ~config ~id ~peer ?stop ~decoder ~handler flow =
  let stop = match stop with Some promise -> promise | None -> forever () in
  Eio.Buf_write.with_flow ~initial_size:config.Config.output_initial_bytes flow @@ fun writer ->
  let closing, resolve_closing = Eio.Promise.create () in
  let request_close reason = if not (Eio.Promise.is_resolved closing) then Eio.Promise.resolve resolve_closing reason in
  let sink =
    Sink.Internal.create ~writer ~limit:config.Config.output_limit_bytes ~on_overflow:(fun () ->
        request_close Disconnect.Output_limit_exceeded)
  in
  let client = Client.Internal.create ~id ~peer ~sink ~close:(fun () -> request_close Disconnect.Killed) in
  let session = handler.Handler.connect client in
  (* Fiber.any cancels the losing branches and returns normally, so the writer
     is still live for the final flush that with_flow performs on exit. *)
  let reason, unexpected =
    match
      Eio.Fiber.any
        [
          (fun () -> Eio.Promise.await closing);
          (fun () ->
            Eio.Promise.await stop;
            Disconnect.Server_stopping);
          (fun () -> read_loop ~config ~decoder ~handler ~session flow);
        ]
    with
    | reason -> (reason, None)
    | exception End_of_file -> (Disconnect.Peer_closed, None)
    | exception (Eio.Exn.Io _ as exn) -> (Disconnect.Transport_error exn, None)
    | exception exn -> (Disconnect.Transport_error exn, Some exn)
  in
  Eio.Cancel.protect (fun () -> handler.Handler.disconnect session reason);
  Option.iter raise unexpected;
  reason
