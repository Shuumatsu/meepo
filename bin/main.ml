let serve (config : Meepo.Config.t) =
  Eio_main.run @@ fun env ->
  let listening address =
    Logs.app (fun report -> report "meepo listening on %a with %d cores" Eio.Net.Sockaddr.pp address config.cores)
  in
  let observe (event : Meepo.Server.event) =
    match event with
    | Connection_ended _ -> Logs.debug (fun report -> report "%a" Meepo.Server.pp_event event)
    | Accept_failed_for_now _ -> Logs.warn (fun report -> report "%a" Meepo.Server.pp_event event)
  in
  let error =
    Meepo.Server.run ~net:(Eio.Stdenv.net env) ~domain_mgr:(Eio.Stdenv.domain_mgr env) ~clock:(Eio.Stdenv.mono_clock env)
      ~listening ~observe config
  in
  Logs.err (fun report -> report "%a" Meepo.Server.pp_error error);
  Cmdliner.Cmd.Exit.some_error

let socket_address =
  let parse text =
    let malformed = Error (Printf.sprintf "%S is not HOST:PORT" text) in
    match String.rindex_opt text ':' with
    | None -> malformed
    | Some colon -> (
        let host = String.sub text 0 colon in
        let host =
          if String.starts_with ~prefix:"[" host && String.ends_with ~suffix:"]" host then String.sub host 1 (colon - 2)
          else host
        in
        match
          (Unix.inet_addr_of_string host, int_of_string_opt (String.sub text (colon + 1) (String.length text - colon - 1)))
        with
        | address, Some port when port >= 0 && port < 65536 -> Ok (`Tcp (Eio_unix.Net.Ipaddr.of_unix address, port))
        | _, (Some _ | None) -> malformed
        | exception Failure _ -> malformed)
  in
  Cmdliner.Arg.Conv.make ~docv:"HOST:PORT" ~parser:parse ~pp:Eio.Net.Sockaddr.pp ()

let config =
  let open Cmdliner in
  let default = Meepo.Config.default in
  let listen =
    Arg.(
      value & opt socket_address default.listen_address
      & info [ "listen" ] ~docv:"HOST:PORT" ~doc:"Accept clients on $(docv), on every core.")
  in
  let cores =
    Arg.(
      value & opt int default.cores
      & info [ "cores" ] ~docv:"N" ~doc:"Serve from $(docv) cores, each with its own listener, event loop and shard.")
  in
  let max_connections =
    Arg.(
      value & opt int default.max_connections
      & info [ "max-connections" ] ~docv:"N" ~doc:"Serve at most $(docv) clients at once, shared evenly among the cores.")
  in
  let assemble listen_address cores max_connections = { default with listen_address; cores; max_connections } in
  Term.(const assemble $ listen $ cores $ max_connections)

let reporting =
  let install style_renderer level =
    Fmt_tty.setup_std_outputs ?style_renderer ();
    Logs.set_level level;
    Logs.set_reporter (Logs_fmt.reporter ~app:Format.err_formatter ());
    Logs_threaded.enable ()
  in
  Cmdliner.Term.(const install $ Fmt_cli.style_renderer () $ Logs_cli.level ())

let command =
  let info =
    Cmdliner.Cmd.info "meepo" ~version:Meepo_core.Version.current
      ~doc:"A per-core, shared-nothing key-value server speaking the Redis protocol"
  in
  Cmdliner.Cmd.make info Cmdliner.Term.(const (fun () config -> serve config) $ reporting $ config)

let () = exit (Cmdliner.Cmd.eval' command)
