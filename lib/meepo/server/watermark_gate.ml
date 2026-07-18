type t = { watermarks : Watermarks.t; mutable used : int; mutable is_open : bool; reopened : Eio.Condition.t }

let create watermarks = { watermarks; used = 0; is_open = true; reopened = Eio.Condition.create () }
let used gate = gate.used
let is_open gate = gate.is_open

let account gate used =
  let was_open = gate.is_open in
  gate.used <- used;
  gate.is_open <- Watermarks.admits gate.watermarks ~was_open ~used;
  if gate.is_open && not was_open then Eio.Condition.broadcast gate.reopened

let charge gate amount = account gate (gate.used + amount)

let release gate amount =
  if amount > gate.used then invalid_arg "Watermark_gate.release: more is released than was charged";
  account gate (gate.used - amount)

let rec wait_for_admission gate =
  if not gate.is_open then begin
    Eio.Condition.await_no_mutex gate.reopened;
    wait_for_admission gate
  end
