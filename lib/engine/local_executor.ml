type 'a execution = { outcome : ('a, Error.t) result; changed_keys : string list }

let deduplicate keys =
  let seen = Hashtbl.create (List.length keys) in
  List.filter
    (fun key ->
      if Hashtbl.mem seen key then false
      else (
        Hashtbl.add seen key ();
        true))
    keys

let result (outcome, changed_keys) = { outcome; changed_keys = deduplicate changed_keys }

let execute : type response.
    keyspace:Keyspace.t -> waits:Wait_registry.t -> now:Time.Instant.t -> response Local_request.t -> response execution =
 fun ~keyspace ~waits ~now request ->
  match request with
  | Local_request.Key request -> result (Keyspace.execute_key keyspace ~now request)
  | String request -> result (Keyspace.execute_string keyspace ~now request)
  | List request -> result (Keyspace.execute_list keyspace ~now request)
  | Blocking request -> (
      match request with
      | Blocking_request.Probe targets -> { outcome = Ok (Keyspace.probe keyspace ~now targets); changed_keys = [] }
      | Attempt_local operation -> result (Keyspace.attempt keyspace ~now operation)
      | Register { operation; targets } ->
          { outcome = Ok (Wait_registry.register waits ~keyspace ~now ~operation ~targets); changed_keys = [] }
      | Rearm operation -> { outcome = Ok (Wait_registry.rearm waits ~keyspace ~now operation); changed_keys = [] }
      | Unregister operation -> { outcome = Ok (Wait_registry.unregister waits operation); changed_keys = [] })
