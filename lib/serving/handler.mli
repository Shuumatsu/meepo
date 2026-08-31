(** What to do with a connection and its frames.

    A handler is built where the frames and the execution layer are both known,
    so its closures carry whatever they need. *)

type ('session, 'frame, 'error) t = {
  connect : Client.t -> 'session;
  handle : 'session -> 'frame -> unit;
      (** Called from the connection's single read fiber, one frame at a time.

          It may suspend for as long as it likes; no further frame of that
          connection is decoded until it returns, so a connection never has two
          frames in flight. Replies are written to {!Client.sink}, which lets a
          frame produce none, one, or many of them.

          It is cancelled when the connection is killed or the server stops, so
          it must release everything it holds on the way out. *)
  decode_error : 'session -> 'error -> unit;
      (** The connection closes once this returns, a desynchronised frame stream
          being unrecoverable. Anything written here is flushed first. *)
  disconnect : 'session -> Disconnect.t -> unit;
      (** Runs under {!Eio.Cancel.protect}, so it completes even while the
          connection is being cancelled. It must not suspend. *)
}
