# Engine

`meepo.engine` implements the synchronous state owned by one shared-nothing
shard. A shard and every mutable value reachable from it may only be accessed
by the OCaml Domain that created the shard.

The library owns deterministic key routing, typed shard-local requests,
keyspace type checks, expiry state, access planning, blocking subscriptions,
and reversible list-pop reservations. It does not create Domains, read clocks,
send messages, suspend fibers, or encode protocol replies.

Runtime code must route requests to the owning Domain and call
`Shard.execute` there. A multi-shard operation must hold the accesses in its
`Access_plan` until it commits or rolls back. Runtime code must buffer
notifications produced by an uncommitted operation.

Blocking registrations are local shard subscriptions. A notification reports
that another coordinated attempt may succeed; it does not complete the
operation. Failed attempts must rearm every registration. Completion, timeout,
cancellation, and disconnect handling belong to the runtime.

Mutable storage values never cross the shard boundary. Requests, results,
plans, and notifications contain immutable snapshots or identifiers.
