module Connection = Meepo_serving.Connection
module Config = Meepo_serving.Config
module Handler = Meepo_serving.Handler
module Sink = Meepo_serving.Sink

let handler =
  {
    Handler.create_session = (fun connection -> connection);
    handle =
      (fun connection frame ->
        ignore (Sink.write (Connection.sink connection) (fun out -> Sink.Bytes_out.add_string out (frame ^ "!\n"))));
    decode_error = (fun _ _ -> ());
    disconnect = (fun _ _ -> ());
  }

let ids = match Connection.Id.Allocator.create ~slot:0 with Ok allocator -> allocator | Error _ -> assert false

let () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  Eio.Switch.run @@ fun sw ->
  let listening, report_listening = Eio.Promise.create () in
  let stop, request_stop = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
      Meepo_serving.run ~sw ~net ~config:Config.default ~ids ~stop ~on_listening:(Eio.Promise.resolve report_listening)
        ~on_error:(fun exn -> failwith (Printexc.to_string exn))
        ~decoder:Line_frames.decoder ~handler
        (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0)));
  let address = Eio.Promise.await listening in
  Eio.Switch.run (fun client_sw ->
      let flow = Eio.Net.connect ~sw:client_sw net address in
      Eio.Flow.copy_string "hi\nthere\n" flow;
      let reader = Eio.Buf_read.of_flow flow ~max_size:1024 in
      assert (Eio.Buf_read.line reader = "hi!");
      assert (Eio.Buf_read.line reader = "there!");
      Eio.Flow.shutdown flow `Send);
  Eio.Promise.resolve request_stop ()
