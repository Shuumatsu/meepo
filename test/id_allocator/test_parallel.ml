module Id = Meepo_id_allocator.Id
module Layout = Meepo_id_allocator.Layout
module Timestamp = Runtime_events.Timestamp

let[@inline] source_ticks () = Timestamp.(get_current () |> to_int64) |> Int64.to_int
let layout = Layout.default
let source_shift = Layout.usable_bits - Layout.logical_timing_bits layout - Layout.sequence_bits layout
let unit_of ticks = ticks lsr source_shift
let slot_of id = Id.to_int id land (Layout.slot_capacity layout - 1)
let slots = 8
let per_slot = 150_000

type sample = { before : int; id : Id.t; after : int }

let allocate_on slot () =
  let allocator = match Meepo_id_allocator.create ~layout ~slot with Ok allocator -> allocator | Error _ -> assert false in
  Array.init per_slot (fun _ ->
      let before = unit_of (source_ticks ()) in
      let id = Meepo_id_allocator.allocate allocator in
      { before; id; after = unit_of (source_ticks ()) })

let () =
  let per_slot_samples = List.init slots (fun slot -> Domain.spawn (allocate_on slot)) |> List.map Domain.join in

  List.iteri
    (fun slot samples ->
      Array.iteri
        (fun index sample ->
          assert (slot_of sample.id = slot);
          if index > 0 then assert (Id.compare samples.(index - 1).id sample.id < 0))
        samples)
    per_slot_samples;

  let all = Array.concat per_slot_samples in
  let seen = Hashtbl.create (Array.length all * 2) in
  Array.iter
    (fun sample ->
      let key = Id.to_int sample.id in
      assert (not (Hashtbl.mem seen key));
      Hashtbl.add seen key ())
    all;
  assert (Hashtbl.length seen = slots * per_slot);

  (* The premise comes from the source, not from the identifiers. Two whole units of gap makes it hold in the allocator's frame
     too, whatever offset its baseline adds. Closer allocations may share a unit, so they are not compared. *)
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
  assert (!compared > slots * per_slot)
