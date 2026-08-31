type 'a execution = { outcome : ('a, Error.t) result; changed_key : string option }

let result (outcome, changed_key) = { outcome; changed_key }

let execute : type response. store:Store.t -> waits:Wait_registry.t -> response Local_request.t -> response execution =
 fun ~store ~waits request ->
  match request with
  | Local_request.Key request -> result (Store.execute_key store request)
  | String request -> result (Store.execute_string store request)
  | List request -> result (Store.execute_list store request)
  | Blocking request -> (
      match request with
      | Blocking_request.Register { operation; key } ->
          { outcome = Ok (Wait_registry.register waits ~store ~operation ~key); changed_key = None }
      | Rearm operation -> { outcome = Ok (Wait_registry.rearm waits ~store operation); changed_key = None }
      | Unregister operation -> { outcome = Ok (Wait_registry.unregister waits operation); changed_key = None })
