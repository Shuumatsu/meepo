module Id = Meepo_id.Id
module Layout = Meepo_id.Layout
module Timestamp = Runtime_events.Timestamp

let[@inline] source_ticks () = Timestamp.(get_current () |> to_int64) |> Int64.to_int
let layout = Layout.default
let source_shift = Layout.usable_bits - Layout.logical_timing_bits layout - Layout.sequence_bits layout
let unit_of ticks = ticks lsr source_shift
let cores = 8
let per_core = 150_000

type sample = { before : int; id : Id.t; after : int }

let allocate_on core_id () =
  let allocator = match Meepo_id.create ~layout ~core_id with Ok allocator -> allocator | Error _ -> assert false in
  Array.init per_core (fun _ ->
      let before = unit_of (source_ticks ()) in
      let id = Meepo_id.allocate allocator in
      { before; id; after = unit_of (source_ticks ()) })

let () =
  let per_core_samples = List.init cores (fun core_id -> Domain.spawn (allocate_on core_id)) |> List.map Domain.join in

  List.iteri
    (fun core_id samples ->
      Array.iteri
        (fun index sample ->
          assert (Id.core_id ~layout sample.id = core_id);
          if index > 0 then assert (Id.compare samples.(index - 1).id sample.id < 0))
        samples)
    per_core_samples;

  let all = Array.concat per_core_samples in
  let seen = Hashtbl.create (Array.length all * 2) in
  Array.iter
    (fun sample ->
      let key = Id.to_int sample.id in
      assert (not (Hashtbl.mem seen key));
      Hashtbl.add seen key ())
    all;
  assert (Hashtbl.length seen = cores * per_core);

  (* The premise comes from the source, not from the identifiers. Requiring two whole units between one allocation completing
     and the next starting makes the premise hold in the allocator's own frame too, whatever offset its baseline adds. Closer
     allocations may share a unit, where sequence and core decide the order instead, so they are not compared. *)
  let by_completion = Array.copy all in
  Array.sort (fun left right -> Int.compare left.after right.after) by_completion;
  let compared = ref 0 in
  let count = Array.length by_completion in
  for index = 0 to count - 2 do
    let earlier = by_completion.(index) in
    let last = Stdlib.min (count - 1) (index + 32) in
    for ahead = index + 1 to last do
      let later = by_completion.(ahead) in
      if earlier.after + 1 < later.before then begin
        incr compared;
        assert (Id.compare earlier.id later.id < 0)
      end
    done
  done;
  assert (!compared > cores * per_core)
