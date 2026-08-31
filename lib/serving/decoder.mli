(** How to turn a byte stream into frames.

    One decoder state is created per connection and is private to that
    connection's read fiber. *)

type ('state, 'frame, 'error) t = {
  create : unit -> 'state;
  feed : 'state -> Cstruct.t -> unit;
  next : 'state -> ('frame option, 'error) result;
      (** [Ok None] reports that the buffered bytes do not yet hold a complete
          frame. An error ends the connection. *)
}
