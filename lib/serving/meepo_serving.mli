(** A TCP frame server: it listens, runs one read fiber per connection, and owns each connection's output buffer and lifetime.
    Framing and frame handling are supplied by the caller.

    {2 Fibers}

    - the accept fiber, running {!run}
    - one read fiber per connection: read, decode, then [Handler.handle] per frame, in order
    - one writer fiber per connection, created by [Eio.Buf_write.with_flow], draining appended frames to the socket

    Every one of them belongs to the domain that called {!run}; nothing here is safe to share with another domain.

    {2 Suspension points}

    - the socket read
    - the writer fiber's socket write
    - anything [Handler.handle] chooses to wait for
    - a connection being closed, or the server being asked to stop

    {2 State shared between fibers}

    A connection's output buffer, reached only through {!Sink.write}, which has no suspension point and therefore appends each
    frame atomically. Frames may be appended from any fiber: a reply from the connection's own read fiber, or a push from
    another connection's.

    A server's identifier allocator, read once per connection as it is set up. Allocating has no suspension point either, so no
    two connections are given the same identifier. *)

module Sink : sig
  (** The write end of a connection.

      Frames may be submitted from any fiber: {!write} contains no suspension point, so a frame can never be interleaved with
      one from another fiber. All fibers writing to a sink must belong to the domain that owns it. *)

  type t
  type error = Output_limit_exceeded | Closed

  (** Byte output as seen by an encoder.

      Only plain buffer appends are exposed, so an encoder written against this signature has no way to suspend. *)
  module Bytes_out : sig
    type t

    val char : t -> char -> unit
    val string : t -> string -> unit
  end

  val write : t -> (Bytes_out.t -> unit) -> (unit, error) result
  (** [write t fill] appends the one complete frame written by [fill].

      [fill] must not suspend. Suspending inside it lets another fiber append to the same buffer mid-frame; a re-entrancy check
      turns that into [Invalid_argument] at the interleaving write rather than a corrupted stream. *)

  val pending_bytes : t -> int
  (** Bytes appended but not yet written to the socket. *)
end

module Connection : sig
  (** A connection, as seen by the layer that handles its frames. *)

  module Id : sig
    (** Identifies a connection among those of every server in the process.

        Identifiers are strictly increasing per allocator and never collide between allocators. *)

    type t

    val to_int : t -> int
    val compare : t -> t -> int
    val equal : t -> t -> bool

    module Allocator : sig
      (** The identifiers of one server.

          Every operation on an allocator runs on the domain that created it, which is the domain serving the connections it
          identifies, so each server holds its own. *)

      type t
      type error = Slot_out_of_range of { slot : int; capacity : int }

      val capacity : int
      (** How many allocators may coexist: a [slot] is at least zero and less than this. *)

      val create : slot:int -> (t, error) result
      (** No two live allocators may be given the same [slot]; that is what keeps their identifiers apart. *)
    end
  end

  type t

  val id : t -> Id.t
  val peer : t -> Eio.Net.Sockaddr.stream
  val sink : t -> Sink.t

  val close : t -> unit
  (** Idempotent, and callable from any fiber. The connection ends with {!Disconnect.Close_requested} once its read fiber
      reaches a cancellation point; output already appended is still flushed. *)
end

module Config : sig
  type t = {
    backlog : int;
    reuse_addr : bool;
    max_connections : int;
    read_chunk_bytes : int;  (** Size of the buffer handed to each socket read. *)
    initial_output_buffer_bytes : int;  (** Initial size of a connection's output buffer. *)
    max_pending_output_bytes : int;
        (** Checked after each frame is appended. A connection whose unwritten output exceeds this is closed with
            {!Disconnect.Output_limit_exceeded}. *)
  }

  val default : t
end

module Decoder : sig
  (** How to turn a byte stream into frames.

      One decoder state is created per connection and is private to that connection's read fiber. *)

  type ('state, 'frame, 'error) t = {
    create : unit -> 'state;
    feed : 'state -> Cstruct.t -> unit;
    next : 'state -> ('frame option, 'error) result;
        (** [Ok None] reports that the buffered bytes do not yet hold a complete frame. An error ends the connection. *)
  }
end

module Disconnect : sig
  type t =
    | Peer_closed
    | Decode_failed
    | Output_limit_exceeded
    | Close_requested
    | Server_stopping
    | Transport_error of exn
    | Unhandled_exception of exn
end

module Handler : sig
  (** What to do with a connection and its frames.

      A handler is built where the frames and the execution layer are both known, so its closures carry whatever they need. *)

  type ('session, 'frame, 'error) t = {
    create_session : Connection.t -> 'session;
    handle : 'session -> 'frame -> unit;
        (** Called from the connection's single read fiber, one frame at a time.

            It may suspend for as long as it likes; no further frame of that connection is decoded until it returns, so a
            connection never has two frames in flight. Replies are written to {!Connection.sink}, which lets a frame produce
            none, one, or many of them.

            It is cancelled when the connection closes or the server stops, so it must release everything it holds on the way
            out. *)
    decode_error : 'session -> 'error -> unit;
        (** The connection closes once this returns, a desynchronised frame stream being unrecoverable. Anything written here is
            flushed first. *)
    disconnect : 'session -> Disconnect.t -> unit;
        (** Runs under {!Eio.Cancel.protect}, so it completes even while the connection is being cancelled. It must not suspend.
        *)
  }
end

val run :
  sw:Eio.Switch.t ->
  net:_ Eio.Net.t ->
  config:Config.t ->
  ids:Connection.Id.Allocator.t ->
  ?stop:'a Eio.Promise.t ->
  ?on_listening:(Eio.Net.Sockaddr.stream -> unit) ->
  on_error:(exn -> unit) ->
  decoder:('decoder_state, 'frame, 'decode_error) Decoder.t ->
  handler:('session, 'frame, 'decode_error) Handler.t ->
  Eio.Net.Sockaddr.stream ->
  'a
(** Listens on the address and serves connections until [stop] is resolved. Each connection takes its identifier from [ids].

    Resolving [stop] stops accepting, asks every connection to finish, and returns once they have. [on_error] reports failures
    that ended a connection but not the server. *)

val serve_connection :
  config:Config.t ->
  ids:Connection.Id.Allocator.t ->
  peer:Eio.Net.Sockaddr.stream ->
  ?stop:'a Eio.Promise.t ->
  decoder:('decoder_state, 'frame, 'decode_error) Decoder.t ->
  handler:('session, 'frame, 'decode_error) Handler.t ->
  _ Eio.Flow.two_way ->
  Disconnect.t
(** Serves one connection on an existing two-way flow. *)
