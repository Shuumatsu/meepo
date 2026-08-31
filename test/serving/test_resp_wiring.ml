module Connection = Meepo_serving.Connection
module Config = Meepo_serving.Config
module Disconnect = Meepo_serving.Disconnect
module Handler = Meepo_serving.Handler
module Resp = Meepo_protocol.Resp
module Resp_reader = Meepo_protocol.Resp_reader
module Sink = Meepo_serving.Sink

(* RESP encoding writes straight into the connection's output buffer: no
   intermediate buffer, and no way for the encoder to suspend mid-frame. *)
module Writer = Meepo_protocol.Resp_writer.Make (Sink.Bytes_out)

let decoder =
  { Meepo_serving.Decoder.create = (fun () -> Resp_reader.create ()); feed = Resp_reader.feed_cstruct; next = Resp_reader.next }

let reply connection value = Sink.write (Connection.sink connection) (fun out -> Writer.write out value)

let handler =
  {
    Handler.create_session = (fun connection -> connection);
    handle =
      (fun connection frame ->
        let answer =
          match frame with
          | Resp.Array (Resp.Bulk_string name :: _) when String.uppercase_ascii name = "PING" -> Resp.Simple_string "PONG"
          | _ -> Resp.Simple_error "ERR unknown command"
        in
        ignore (reply connection answer));
    decode_error = (fun connection _ -> ignore (reply connection (Resp.Simple_error "ERR Protocol error")));
    disconnect = (fun _ _ -> ());
  }

let peer = `Tcp (Eio.Net.Ipaddr.V4.loopback, 6379)
let ids = match Connection.Id.Allocator.create ~slot:0 with Ok allocator -> allocator | Error _ -> assert false

let () =
  Eio_mock.Backend.run @@ fun () ->
  let flow = Recording_flow.create [ Recording_flow.Data "*1\r\n$4\r\nPING\r\n*1\r\n$4\r\nPING\r\n"; Recording_flow.Eof ] in
  let reason = Meepo_serving.serve_connection ~config:Config.default ~ids ~peer ~decoder ~handler (Recording_flow.flow flow) in
  assert (reason = Disconnect.Peer_closed);
  assert (Recording_flow.batches flow = [ "+PONG\r\n+PONG\r\n" ])
