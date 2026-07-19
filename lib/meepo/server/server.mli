module Connection : sig
  type ending = Peer_closed | Rejected of Meepo_core.Redis.Wire.Assembly_error.t | Receive_failed of exn | Send_failed of exn

  val pp_ending : Format.formatter -> ending -> unit
end

type core_error = Accept_failed of exn

type error =
  | Invalid_config of Config.error
  | Bind_failed of exn
  | Core_stopped of { core : Meepo_core.Cores.Core_id.t; error : core_error }

type event =
  | Connection_ended of { core : Meepo_core.Cores.Core_id.t; client_id : int; ending : Connection.ending }
  | Accept_failed_for_now of { core : Meepo_core.Cores.Core_id.t; failure : exn }

val run :
  net:_ Eio.Net.t ->
  domain_mgr:_ Eio.Domain_manager.t ->
  clock:_ Eio.Time.Mono.t ->
  ?listening:(Eio.Net.Sockaddr.stream -> unit) ->
  ?observe:(event -> unit) ->
  Config.t ->
  error

val pp_error : Format.formatter -> error -> unit
val pp_event : Format.formatter -> event -> unit
