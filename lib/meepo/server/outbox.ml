type phase = Reading | Draining

type t = {
  held : Buffer.t;
  mutable flush_requested : bool;
  mutable phase : phase;
  connection : Watermark_gate.t;
  core : Watermark_gate.t;
  sendable : Eio.Condition.t;
}

let create watermarks ~core =
  {
    held = Buffer.create 256;
    flush_requested = false;
    phase = Reading;
    connection = Watermark_gate.create watermarks;
    core;
    sendable = Eio.Condition.create ();
  }

let charge outbox bytes =
  Watermark_gate.charge outbox.connection bytes;
  Watermark_gate.charge outbox.core bytes

let release outbox bytes =
  Watermark_gate.release outbox.connection bytes;
  Watermark_gate.release outbox.core bytes

let reply outbox response =
  let before = Buffer.length outbox.held in
  Meepo_core.Redis.Wire.Response.encode outbox.held response;
  charge outbox (Buffer.length outbox.held - before)

let has_room outbox = Watermark_gate.is_open outbox.connection && Watermark_gate.is_open outbox.core

let flush outbox =
  if outbox.phase = Reading && Buffer.length outbox.held > 0 then begin
    outbox.flush_requested <- true;
    Eio.Condition.broadcast outbox.sendable
  end

let wait_for_room outbox =
  if not (has_room outbox) then begin
    flush outbox;
    Watermark_gate.wait_for_admission outbox.connection;
    Watermark_gate.wait_for_admission outbox.core
  end

let finish_reading outbox =
  outbox.phase <- Draining;
  Eio.Condition.broadcast outbox.sendable

let rec next_to_send outbox =
  if Buffer.length outbox.held > 0 && (outbox.flush_requested || outbox.phase = Draining) then begin
    let chunk = Buffer.contents outbox.held in
    Buffer.clear outbox.held;
    outbox.flush_requested <- false;
    Some chunk
  end
  else if outbox.phase = Draining then None
  else begin
    Eio.Condition.await_no_mutex outbox.sendable;
    next_to_send outbox
  end

let confirm_sent outbox ~bytes = release outbox bytes

let discard outbox =
  Buffer.reset outbox.held;
  release outbox (Watermark_gate.used outbox.connection)
