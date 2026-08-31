module Connection = Connection
module Config = Config
module Decoder = Connection.Decoder
module Disconnect = Connection.Disconnect
module Handler = Connection.Handler
module Sink = Sink

(* Nagle holds a small reply back waiting for an outstanding ACK, which shows up
   as tens of milliseconds at the end of a pipelined batch. *)
let disable_nagle flow peer =
  match peer with `Tcp _ -> Eio.Net.setsockopt flow Eio.Net.Sockopt.TCP_NODELAY true | `Unix _ -> ()

let run ~sw ~net ~config ~ids ?stop ?on_listening ~on_error ~decoder ~handler address =
  let socket = Eio.Net.listen ~reuse_addr:config.Config.reuse_addr ~backlog:config.Config.backlog ~sw net address in
  Option.iter (fun report -> report (Eio.Net.listening_addr socket)) on_listening;
  Eio.Net.run_server ?stop ~max_connections:config.Config.max_connections ~on_error socket (fun flow peer ->
      disable_nagle flow peer;
      ignore (Connection.serve ~config ~ids ~peer ?stop ~decoder ~handler flow : Disconnect.t))

let serve_connection = Connection.serve
