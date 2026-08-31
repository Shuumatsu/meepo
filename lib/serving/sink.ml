type error = Output_limit_exceeded | Closed

module Bytes_out : Meepo_byte_sink.S with type t = Eio.Buf_write.t = struct
  type t = Eio.Buf_write.t

  let add_char = Eio.Buf_write.char
  let add_string writer text = Eio.Buf_write.string writer text
end

type t = { writer : Eio.Buf_write.t; limit : int; on_overflow : unit -> unit; mutable filling : bool; mutable closed : bool }

let pending_bytes sink = Eio.Buf_write.pending_bytes sink.writer

let write sink fill =
  if sink.closed || Eio.Buf_write.is_closed sink.writer then Error Closed
  else if sink.filling then invalid_arg "Meepo_serving.Sink.write: the fill callback suspended"
  else begin
    sink.filling <- true;
    Fun.protect ~finally:(fun () -> sink.filling <- false) (fun () -> fill sink.writer);
    if Eio.Buf_write.pending_bytes sink.writer > sink.limit then begin
      sink.closed <- true;
      sink.on_overflow ();
      Error Output_limit_exceeded
    end
    else Ok ()
  end

let create ~writer ~limit ~on_overflow = { writer; limit; on_overflow; filling = false; closed = false }
