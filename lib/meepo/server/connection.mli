type ending = Peer_closed | Rejected of Meepo_core.Redis.Wire.Assembly_error.t | Receive_failed of exn | Send_failed of exn

val serve :
  _ Eio.Flow.two_way ->
  engine:Meepo_core.Engine.t ->
  clock:_ Eio.Time.Mono.t ->
  client_id:int ->
  limits:Config.connection_limits ->
  core_output:Watermark_gate.t ->
  ending

val pp_ending : Format.formatter -> ending -> unit
