type ('session, 'frame, 'error) t = {
  connect : Client.t -> 'session;
  handle : 'session -> 'frame -> unit;
  decode_error : 'session -> 'error -> unit;
  disconnect : 'session -> Disconnect.t -> unit;
}
