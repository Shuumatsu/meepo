module Connection = Meepo_serving.Connection
module Config = Meepo_serving.Config
module Disconnect = Meepo_serving.Disconnect
module Handler = Meepo_serving.Handler
module Sink = Meepo_serving.Sink

let peer = `Tcp (Eio.Net.Ipaddr.V4.loopback, 6379)
let config = { Config.default with read_chunk_bytes = 64; initial_output_buffer_bytes = 64; max_pending_output_bytes = 32 }
let send connection text = Sink.write (Connection.sink connection) (fun out -> Sink.Bytes_out.add_string out text)

type observed = { mutable frames : string list; mutable reason : Disconnect.t option; mutable errors : int }

let handler ?(on_frame = fun connection frame -> ignore (send connection (frame ^ "!"))) () =
  let observed = { frames = []; reason = None; errors = 0 } in
  let handler =
    {
      Handler.create_session = (fun connection -> connection);
      handle =
        (fun connection frame ->
          observed.frames <- frame :: observed.frames;
          on_frame connection frame);
      decode_error =
        (fun connection _ ->
          observed.errors <- observed.errors + 1;
          ignore (send connection "-ERR protocol\n"));
      disconnect = (fun _ reason -> observed.reason <- Some reason);
    }
  in
  (handler, observed)

let ids_exn ~slot = match Connection.Id.Allocator.create ~slot with Ok allocator -> allocator | Error _ -> assert false

let run ?stop ?(ids = ids_exn ~slot:0) ~handler actions =
  let flow = Recording_flow.create actions in
  let reason =
    Meepo_serving.serve_connection ~config ~ids ~peer ?stop ~decoder:Line_frames.decoder ~handler (Recording_flow.flow flow)
  in
  (reason, flow)

let frames observed = List.rev observed.frames

(* Two frames arriving in one read are executed in order, and their replies
   leave in a single write: nothing decides when to flush. *)
let test_pipelining () =
  Eio_mock.Backend.run @@ fun () ->
  let handler, observed = handler () in
  let reason, flow = run ~handler [ Recording_flow.Data "one\ntwo\n"; Recording_flow.Eof ] in
  assert (frames observed = [ "one"; "two" ]);
  assert (reason = Disconnect.Peer_closed);
  assert (observed.reason = Some Disconnect.Peer_closed);
  assert (Recording_flow.batches flow = [ "one!two!" ])

(* A frame split across two reads is only handled once complete. *)
let test_partial_frame () =
  Eio_mock.Backend.run @@ fun () ->
  let handler, observed = handler () in
  let reason, flow = run ~handler [ Recording_flow.Data "on"; Recording_flow.Data "e\n"; Recording_flow.Eof ] in
  assert (frames observed = [ "one" ]);
  assert (reason = Disconnect.Peer_closed);
  assert (Recording_flow.written flow = "one!")

(* The handler's error reply is flushed before the connection goes away. *)
let test_decode_error () =
  Eio_mock.Backend.run @@ fun () ->
  let handler, observed = handler () in
  let reason, flow = run ~handler [ Recording_flow.Data (String.make 40 'x'); Recording_flow.Block ] in
  assert (frames observed = []);
  assert (observed.errors = 1);
  assert (reason = Disconnect.Decode_failed);
  assert (Recording_flow.written flow = "-ERR protocol\n")

(* Closing from inside the handler still delivers the reply it already wrote. *)
let test_close () =
  Eio_mock.Backend.run @@ fun () ->
  let handler, observed =
    handler
      ~on_frame:(fun connection frame ->
        ignore (send connection (frame ^ "!"));
        Connection.close connection)
      ()
  in
  let reason, flow = run ~handler [ Recording_flow.Data "bye\n"; Recording_flow.Block ] in
  assert (frames observed = [ "bye" ]);
  assert (reason = Disconnect.Close_requested);
  assert (observed.reason = Some Disconnect.Close_requested);
  assert (Recording_flow.written flow = "bye!")

let test_stop () =
  Eio_mock.Backend.run @@ fun () ->
  let stop, request_stop = Eio.Promise.create () in
  let handler, observed =
    handler
      ~on_frame:(fun connection frame ->
        ignore (send connection (frame ^ "!"));
        if not (Eio.Promise.is_resolved stop) then Eio.Promise.resolve request_stop ())
      ()
  in
  let reason, flow = run ~stop ~handler [ Recording_flow.Data "last\ny\n"; Recording_flow.Block ] in
  (* The frame already decoded is still executed; the loop stops at the next read. *)
  assert (frames observed = [ "last"; "y" ]);
  assert (reason = Disconnect.Server_stopping);
  assert (Recording_flow.written flow = "last!y!")

let test_output_limit () =
  Eio_mock.Backend.run @@ fun () ->
  let rejected = ref None in
  let handler, observed = handler ~on_frame:(fun connection _ -> rejected := Some (send connection (String.make 40 'y'))) () in
  let reason, _ = run ~handler [ Recording_flow.Data "big\n"; Recording_flow.Block ] in
  assert (frames observed = [ "big" ]);
  assert (!rejected = Some (Error Sink.Output_limit_exceeded));
  assert (reason = Disconnect.Output_limit_exceeded);
  (* The sink stays closed afterwards. *)
  assert (observed.reason = Some Disconnect.Output_limit_exceeded)

(* A connection is identified by what its server's allocator hands out, so identifiers follow arrival within one server and
   servers never hand out the same one. *)
let test_connection_ids () =
  Eio_mock.Backend.run @@ fun () ->
  let seen = ref [] in
  let handler =
    {
      Handler.create_session =
        (fun connection ->
          seen := Connection.id connection :: !seen;
          connection);
      handle = (fun _ _ -> ());
      decode_error = (fun _ _ -> ());
      disconnect = (fun _ _ -> ());
    }
  in
  let ids = ids_exn ~slot:0 in
  ignore (run ~ids ~handler [ Recording_flow.Eof ]);
  ignore (run ~ids ~handler [ Recording_flow.Eof ]);
  ignore (run ~ids:(ids_exn ~slot:1) ~handler [ Recording_flow.Eof ]);
  match List.rev !seen with
  | [ first; second; elsewhere ] ->
      assert (Connection.Id.compare first second < 0);
      assert ((not (Connection.Id.equal elsewhere first)) && not (Connection.Id.equal elsewhere second));
      assert (Connection.Id.to_int first > 0)
  | _ -> assert false

let test_allocator_slots () =
  let capacity = Connection.Id.Allocator.capacity in
  assert (capacity = 256);
  assert (Result.is_ok (Connection.Id.Allocator.create ~slot:(capacity - 1)));
  List.iter
    (fun slot ->
      match Connection.Id.Allocator.create ~slot with
      | Ok _ -> assert false
      | Error (Slot_out_of_range refused) -> assert (refused.slot = slot && refused.capacity = capacity))
    [ -1; capacity ]

(* The safety net behind "the fill callback must not suspend": a suspending
   callback is caught deterministically at the interleaving write. *)
let test_suspending_fill_is_detected () =
  Eio_mock.Backend.run @@ fun () ->
  let caught = ref false in
  let handler, observed =
    handler
      ~on_frame:(fun connection _ ->
        Eio.Fiber.both
          (fun () ->
            ignore
              (Sink.write (Connection.sink connection) (fun out ->
                   Eio.Fiber.yield ();
                   Sink.Bytes_out.add_string out "slow\n")))
          (fun () -> ignore (send connection "fast\n")))
      ()
  in
  (try ignore (run ~handler [ Recording_flow.Data "go\n"; Recording_flow.Block ]) with Invalid_argument _ -> caught := true);
  assert !caught;
  match observed.reason with Some (Disconnect.Unhandled_exception (Invalid_argument _)) -> () | _ -> assert false

let () =
  test_pipelining ();
  test_partial_frame ();
  test_decode_error ();
  test_close ();
  test_stop ();
  test_output_limit ();
  test_connection_ids ();
  test_allocator_slots ();
  test_suspending_fill_is_detected ()
