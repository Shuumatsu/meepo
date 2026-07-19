module Core_id = Meepo_core.Cores.Core_id
module Engine = Meepo_core.Engine

type error = Accept_failed of exn

type event =
  | Connection_ended of { core : Core_id.t; client_id : int; ending : Connection.ending }
  | Accept_failed_for_now of { core : Core_id.t; failure : exn }

let delivery_stride = 32

let microseconds_since epoch clock () =
  Int64.to_int (Int64.div (Mtime.Span.to_uint64_ns (Mtime.span epoch (Eio.Time.Mono.now clock))) 1000L)

let rec deliver_messages engine mailboxes core ~delivered =
  let from, message = Mailboxes.next_incoming mailboxes core in
  Engine.receive engine ~from message;
  if (delivered + 1) mod delivery_stride = 0 then Eio.Fiber.yield ();
  deliver_messages engine mailboxes core ~delivered:(delivered + 1)

let rec sweep_registrations engine sweep_needed =
  if Engine.needs_sweep engine then begin
    Eio.Fiber.yield ();
    Engine.sweep engine
  end
  else Eio.Condition.await_no_mutex sweep_needed;
  sweep_registrations engine sweep_needed

let start_engine ~sw ~core ~mailboxes ~clock ~epoch (settings : Config.t) =
  if settings.cores = 1 then Engine.single_core ()
  else begin
    let sweep_needed = Eio.Condition.create () in
    let engine =
      Engine.on_core ~mailbox:(Mailboxes.outgoing mailboxes core) ~physical_clock:(microseconds_since epoch clock)
        ~bucket_bits:settings.vll_bucket_bits
        ~sweep_needed:(fun () -> Eio.Condition.broadcast sweep_needed)
        ()
    in
    Eio.Fiber.fork_daemon ~sw (fun () -> deliver_messages engine mailboxes core ~delivered:0);
    Eio.Fiber.fork_daemon ~sw (fun () -> sweep_registrations engine sweep_needed);
    engine
  end

let is_transient = function
  | Eio.Io (Eio.Net.E (Connection_reset _), _) -> true
  | Eio.Io (Eio.Exn.X (Eio_unix.Unix_error ((EMFILE | ENFILE | ENOMEM | EINTR | EAGAIN), _, _)), _) -> true
  | _ -> false

let serve ~core ~listener ~mailboxes ~clock ~epoch ~observe (validated : Config.validated) =
  Eio.Switch.run @@ fun sw ->
  let settings = validated.settings in
  let engine = start_engine ~sw ~core ~mailboxes ~clock ~epoch settings in
  let core_output = Watermark_gate.create validated.core_output in
  let permits = Eio.Semaphore.make (Config.connection_permits validated ~core:(Core_id.to_int core)) in
  let client_id ordinal = (ordinal * settings.cores) + Core_id.to_int core in
  let serve_connection flow ~client_id =
    Fun.protect
      ~finally:(fun () ->
        Eio.Flow.close flow;
        Eio.Semaphore.release permits)
      (fun () ->
        let ending = Connection.serve flow ~engine ~clock ~client_id ~limits:settings.limits ~core_output in
        observe (Connection_ended { core; client_id; ending });
        `Stop_daemon)
  in
  let rec accept ~accepted =
    Eio.Semaphore.acquire permits;
    match Eio.Net.accept ~sw listener with
    | flow, _peer ->
        let accepted = accepted + 1 in
        Eio.Fiber.fork_daemon ~sw (fun () -> serve_connection flow ~client_id:(client_id accepted));
        accept ~accepted
    | exception (Eio.Io _ as failure) when is_transient failure ->
        Eio.Semaphore.release permits;
        observe (Accept_failed_for_now { core; failure });
        Eio.Fiber.yield ();
        accept ~accepted
    | exception (Eio.Io _ as failure) ->
        Eio.Semaphore.release permits;
        Accept_failed failure
  in
  accept ~accepted:0

let pp_error formatter (Accept_failed failure) = Format.fprintf formatter "accepting failed: %a" Eio.Exn.pp failure

let pp_event formatter = function
  | Connection_ended { core; client_id; ending } ->
      Format.fprintf formatter "core %a: client %d ended: %a" Core_id.pp core client_id Connection.pp_ending ending
  | Accept_failed_for_now { core; failure } ->
      Format.fprintf formatter "core %a: accepting failed for now: %a" Core_id.pp core Eio.Exn.pp failure
