let serve ~config ?stop ~on_error ~decoder ~handler socket =
  Eio.Net.run_server ?stop ~max_connections:config.Config.max_connections ~on_error socket (fun flow peer ->
      let id = Client_id.Internal.fresh () in
      ignore (Connection.run ~config ~id ~peer ?stop ~decoder ~handler flow : Disconnect.t))

let run ~sw ~net ~config ?stop ?on_listening ~on_error ~decoder ~handler address =
  let socket =
    Eio.Net.listen ~reuse_addr:config.Config.reuse_addr ~backlog:config.Config.backlog ~sw net address
  in
  Option.iter (fun report -> report (Eio.Net.listening_addr socket)) on_listening;
  serve ~config ?stop ~on_error ~decoder ~handler socket
