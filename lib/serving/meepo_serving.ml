(** A TCP frame server: it listens, runs one read fiber per connection, and owns
    each connection's output buffer and lifetime. Framing and frame handling are
    supplied by the caller.

    {2 Fibers}

    - the accept fiber, running {!run}
    - one read fiber per connection: read, decode, then [Handler.handle] per
      frame, in order
    - one writer fiber per connection, created by [Eio.Buf_write.with_flow],
      draining appended frames to the socket

    Every one of them belongs to the domain that called {!run}; nothing here is
    safe to share with another domain.

    {2 Suspension points}

    - the socket read
    - the writer fiber's socket write
    - anything [Handler.handle] chooses to wait for
    - a client being killed, or the server being asked to stop

    {2 State shared between fibers}

    A connection's output buffer, reached only through {!Sink.write}, which has
    no suspension point and therefore appends each frame atomically. Frames may
    be appended from any fiber: a reply from the connection's own read fiber, or
    a push from another connection's. *)

module Client = Client
module Client_id = Client_id
module Config = Config
module Decoder = Decoder
module Disconnect = Disconnect
module Handler = Handler
module Sink = Sink

(** [run ~sw ~net ~config ~on_error ~decoder ~handler address] listens on
    [address] and serves connections until [stop] is resolved.

    Resolving [stop] stops accepting, asks every connection to finish, and
    returns once they have. [on_error] reports failures that killed a connection
    but not the server. *)
let run = Listener.run

(** [serve] is {!run} on a socket you listened on yourself. *)
let serve = Listener.serve

(** [handle] is one connection on any two-way flow, which is what tests drive. *)
let handle = Connection.run
