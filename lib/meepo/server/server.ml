module Core_id = Meepo_core.Cores.Core_id
module Connection = Connection

type core_error = Per_core.error = Accept_failed of exn
type error = Invalid_config of Config.error | Bind_failed of exn | Core_stopped of { core : Core_id.t; error : core_error }

type event = Per_core.event =
  | Connection_ended of { core : Core_id.t; client_id : int; ending : Connection.ending }
  | Accept_failed_for_now of { core : Core_id.t; failure : exn }

let bind ~sw net (config : Config.t) =
  let listen address = Eio.Net.listen ~reuse_addr:true ~reuse_port:true ~backlog:config.backlog ~sw net address in
  match
    let first = listen config.listen_address in
    let bound = Eio.Net.listening_addr first in
    (bound, first :: List.init (config.cores - 1) (fun _ -> listen bound))
  with
  | bound -> Ok bound
  | exception (Eio.Io _ as failure) -> Error (Bind_failed failure)

let serve ~domain_mgr ~clock ~observe listeners (validated : Config.validated) =
  let mailboxes = Mailboxes.create ~cores:validated.settings.cores in
  let epoch = Eio.Time.Mono.now clock in
  let on_its_domain index listener () =
    let core = Core_id.of_int index in
    Eio.Domain_manager.run domain_mgr (fun () ->
        Core_stopped { core; error = Per_core.serve ~core ~listener ~mailboxes ~clock ~epoch ~observe validated })
  in
  Eio.Fiber.any (List.mapi on_its_domain listeners)

let run ~net ~domain_mgr ~clock ?(listening = ignore) ?(observe = ignore) config =
  match Config.validate config with
  | Error error -> Invalid_config error
  | Ok validated -> (
      Eio.Switch.run @@ fun sw ->
      match bind ~sw net validated.settings with
      | Error error -> error
      | Ok (address, listeners) ->
          listening address;
          serve ~domain_mgr ~clock ~observe listeners validated)

let pp_error formatter = function
  | Invalid_config error -> Format.fprintf formatter "invalid configuration: %a" Config.pp_error error
  | Bind_failed failure -> Format.fprintf formatter "binding failed: %a" Eio.Exn.pp failure
  | Core_stopped { core; error } -> Format.fprintf formatter "core %a stopped: %a" Core_id.pp core Per_core.pp_error error

let pp_event = Per_core.pp_event
