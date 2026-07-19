type error = Accept_failed of exn

type event =
  | Connection_ended of { core : Meepo_core.Cores.Core_id.t; client_id : int; ending : Connection.ending }
  | Accept_failed_for_now of { core : Meepo_core.Cores.Core_id.t; failure : exn }

val serve :
  core:Meepo_core.Cores.Core_id.t ->
  listener:_ Eio.Net.listening_socket ->
  mailboxes:Meepo_core.Engine.Message.t Mailboxes.t ->
  clock:_ Eio.Time.Mono.t ->
  epoch:Mtime.t ->
  observe:(event -> unit) ->
  Config.validated ->
  error

val pp_error : Format.formatter -> error -> unit
val pp_event : Format.formatter -> event -> unit
