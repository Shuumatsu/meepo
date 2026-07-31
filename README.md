# Meepo

A per-core, shared-nothing, in-memory key-value server that speaks the Redis protocol, written in OCaml on [Eio](https://github.com/ocaml-multicore/eio).

## Design

- Every core runs one event loop and owns one shard. A shard's data is touched only by its own core.
- Conflicting operations are ordered by very lightweight locking (VLL), described in [Lightweight Locking for Main Memory Database Systems](https://www.vldb.org/pvldb/vol6/p145-ren.pdf). Each shard maintains its own VLL instance.
- Cross-shard operations are coordinated by a protocol built on top of VLL. Cores exchange messages and never access one another's storage.
- Every core accepts clients on its own listener, bound with `SO_REUSEPORT`.

Meepo is both a standalone server and an embeddable library:

- `meepo.core` is the protocol-agnostic engine and the Redis layer built on top of it. It is a deterministic state machine that depends on the standard library only; the host supplies I/O, the clock and the channels between cores.
- `meepo` is the server: an Eio runtime around the core.
- `meepo.simulated` is a deployment of several cores on one thread: the driver delivers the messages between cores one at a time and advances each core's clock, so every interleaving is reproducible.

## Commands

```
GET key
SET key value
MGET key [key ...]
MSET key value [key value ...]
DEL key [key ...]
RPUSH key element [element ...]
LPOP key
BLPOP key timeout
MULTI
EXEC
DISCARD
PING [message]
HELLO [3]
```

Replies are encoded as RESP3.

## Getting started

Meepo needs OCaml 5.4 or later.

```sh
opam install . --deps-only --with-test
dune build
dune test
dune exec meepo -- --listen 127.0.0.1:6380 --cores 4
```

```sh
redis-cli -p 6380 SET greeting hello
redis-cli -p 6380 GET greeting
```

`dune exec meepo -- --help` lists every option.

## Limitations

- Data lives in memory only: there is no persistence and no replication.
- On macOS the kernel hands every connection to a single listener, so one core serves all clients while keys still spread over every shard. Linux spreads connections across the cores.
