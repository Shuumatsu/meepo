type t = { mutable buffer : Bytes.t; mutable first : int; mutable last : int; limit : int }

let create ~limit = { buffer = Bytes.empty; first = 0; last = 0; limit }
let length t = t.last - t.first

let get t index =
  if index < 0 || index >= length t then invalid_arg "Unprocessed.get: index outside the unprocessed bytes";
  Bytes.get t.buffer (t.first + index)

let sub t ~offset ~length:count =
  if offset < 0 || count < 0 || offset + count > length t then
    invalid_arg "Unprocessed.sub: range outside the unprocessed bytes";
  Bytes.sub_string t.buffer (t.first + offset) count

let consume t count =
  if count < 0 || count > length t then invalid_arg "Unprocessed.consume: more than the unprocessed bytes";
  t.first <- t.first + count;
  if t.first = t.last then begin
    t.first <- 0;
    t.last <- 0
  end

let make_room t ~required =
  let pending = length t in
  if t.first >= pending && Bytes.length t.buffer >= required then Bytes.blit t.buffer t.first t.buffer 0 pending
  else begin
    let grown = Bytes.create (2 * required) in
    Bytes.blit t.buffer t.first grown 0 pending;
    t.buffer <- grown
  end;
  t.first <- 0;
  t.last <- pending

let append t arrived =
  let arriving = String.length arrived in
  let required = length t + arriving in
  if required > t.limit then Error `Limit_exceeded
  else begin
    if Bytes.length t.buffer - t.last < arriving then make_room t ~required;
    Bytes.blit_string arrived 0 t.buffer t.last arriving;
    t.last <- t.last + arriving;
    Ok ()
  end
