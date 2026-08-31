module Id = struct
  type t = int

  let to_int identifier = identifier
  let compare = Int.compare
  let last = ref 0

  let fresh () =
    incr last;
    !last
end

type t = { id : Id.t; peer : Eio.Net.Sockaddr.stream; sink : Sink.t; close : unit -> unit }

let id connection = connection.id
let peer connection = connection.peer
let sink connection = connection.sink
let close connection = connection.close ()
let create ~id ~peer ~sink ~close = { id; peer; sink; close }

module Disconnect = struct
  type t =
    | Peer_closed
    | Decode_failed
    | Output_limit_exceeded
    | Close_requested
    | Server_stopping
    | Transport_error of exn
    | Unhandled_exception of exn
end

module Decoder = struct
  type ('state, 'frame, 'error) t = {
    create : unit -> 'state;
    feed : 'state -> Cstruct.t -> unit;
    next : 'state -> ('frame option, 'error) result;
  }
end

module Handler = struct
  type connection = t

  type ('session, 'frame, 'error) t = {
    create_session : connection -> 'session;
    handle : 'session -> 'frame -> unit;
    decode_error : 'session -> 'error -> unit;
    disconnect : 'session -> Disconnect.t -> unit;
  }
end

let never_resolves () = fst (Eio.Promise.create ())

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

let serve ~config ~peer ?stop ~decoder ~handler (flow : _ Eio.Flow.two_way) =
  let id = Id.fresh () in
  let stop = match stop with Some promise -> promise | None -> never_resolves () in
  Eio.Buf_write.with_flow ~initial_size:config.Config.initial_output_buffer_bytes flow @@ fun writer ->
  let closing, resolve_closing = Eio.Promise.create () in
  let request_close reason = if not (Eio.Promise.is_resolved closing) then Eio.Promise.resolve resolve_closing reason in
  let sink =
    Sink.create ~writer ~limit:config.Config.max_pending_output_bytes ~on_overflow:(fun () ->
        request_close Disconnect.Output_limit_exceeded)
  in
  let connection = create ~id ~peer ~sink ~close:(fun () -> request_close Disconnect.Close_requested) in
  let session = handler.Handler.create_session connection in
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
    | exception exn -> (Disconnect.Unhandled_exception exn, Some exn)
  in
  Eio.Cancel.protect (fun () -> handler.Handler.disconnect session reason);
  Option.iter raise unexpected;
  reason
