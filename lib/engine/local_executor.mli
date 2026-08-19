type 'a execution = { outcome : ('a, Error.t) result; changed_keys : string list }

val execute : keyspace:Keyspace.t -> waits:Wait_registry.t -> now:Time.Instant.t -> 'a Local_request.t -> 'a execution
