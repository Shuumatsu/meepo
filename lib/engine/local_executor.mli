type 'a execution = { outcome : ('a, Error.t) result; changed_key : string option }

val execute : store:Store.t -> waits:Wait_registry.t -> 'a Local_request.t -> 'a execution
