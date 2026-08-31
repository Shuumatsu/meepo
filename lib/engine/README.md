# Engine

`meepo.engine` implements the synchronous state owned by one shared-nothing
shard. A shard and every mutable value reachable from it may only be accessed
by the OCaml Domain that created the shard.

The library owns deterministic key routing, typed shard-local requests,
value type checks, access planning, and blocking subscriptions. It does not
create Domains, read clocks, send messages, suspend fibers, or encode protocol
replies.

Runtime code must route requests to the owning Domain and call
`Shard.execute` there. Every shard-local request addresses one key. A
multi-key operation is a sequence of such requests, and runtime code must hold
its accesses in an `Access_plan` until the operation commits or rolls back.
Runtime code must buffer notifications produced by an uncommitted operation.

Blocking registrations are local shard subscriptions. A notification reports
that a retry may succeed; it does not complete the operation. A failed attempt
must rearm the registration. Completion, timeout, cancellation, and disconnect
handling belong to the runtime.

Mutable storage values never cross the shard boundary. Requests, results,
plans, and notifications contain immutable snapshots or identifiers.
