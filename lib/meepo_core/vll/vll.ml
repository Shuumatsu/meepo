module Sort_key = Sort_key

module Mode = struct
  type t = Access.mode = Shared | Exclusive
end

module Access = Access
module Registration_id = Slots.Ticket

type admitted = { id : Registration_id.t; key : Sort_key.t; granted : bool }
type advanced = { granted : bool; unblocked : Registration_id.t option }
type 'payload departed = { key : Sort_key.t; payload : 'payload; granted : Registration_id.t option }
type not_outstanding = Not_outstanding
type 'payload registration = { id : Registration_id.t; key : Sort_key.t; granted : bool; payload : 'payload; access : Access.t }
type phase = Queued | Granted

type 'payload entry = {
  id : Registration_id.t;
  mutable key : Sort_key.t;
  access : Access.t;
  mutable phase : phase;
  payload : 'payload;
}

type 'payload suspended_sweep = { cursor : 'payload entry Chain.node; blocked_before : int }

type 'payload t = {
  bucket_bits : int;
  entries : 'payload entry Chain.node Slots.t;
  order : 'payload entry Chain.t;
  occupancy : Occupancy.t;
  scratch : Scratch.t;
  mutable queued : int;
  mutable departed_since_sweep : bool;
  mutable suspended_sweep : 'payload suspended_sweep option;
}

type leave = Departure | Relocation
type 'payload resumption = From_head | Nowhere | From of 'payload suspended_sweep

let max_bucket_bits = Access.max_bucket_bits

let create ~bucket_bits =
  if bucket_bits < 0 || bucket_bits > max_bucket_bits then invalid_arg "Vll.create: bucket_bits out of range";
  let index_count = Access.index_count ~bucket_bits in
  {
    bucket_bits;
    entries = Slots.create ();
    order = Chain.create ();
    occupancy = Occupancy.create ~index_count;
    scratch = Scratch.create ~index_count;
    queued = 0;
    departed_since_sweep = false;
    suspended_sweep = None;
  }

let bucket vll hash = Access.bucket ~bucket_bits:vll.bucket_bits hash
let access vll accesses = Access.of_accesses ~bucket_bits:vll.bucket_bits accesses
let grants_at_tail vll access = not (Occupancy.conflicts vll.occupancy access)
let key_of node = (Chain.value node).key
let precedes left right = Sort_key.compare left right < 0

let conflicts_before vll successor access ~own =
  let conflicting_from successor index =
    let rec count conflicting = function
      | None -> conflicting
      | Some node ->
          let conflicting =
            if Access.conflicts_with_index (Chain.value node).access index then conflicting + 1 else conflicting
          in
          count conflicting (Chain.next node)
    in
    count 0 successor
  in
  Access.exists
    (fun index ->
      let total = Occupancy.contention vll.occupancy index in
      let own = match own with Some own when Access.conflicts_with_index own index -> 1 | Some _ | None -> 0 in
      total > 0 && total > own + conflicting_from successor index)
    access

let grant vll (entry : _ entry) =
  entry.phase <- Granted;
  vll.queued <- vll.queued - 1

let grant_queued_head vll =
  match Chain.first vll.order with
  | Some head when (Chain.value head).phase = Queued ->
      let entry = Chain.value head in
      grant vll entry;
      Some entry.id
  | Some _ | None -> None

let resumption_after vll leaving leave =
  match vll.suspended_sweep with
  | None -> From_head
  | Some suspended ->
      vll.suspended_sweep <- None;
      if leaving == suspended.cursor then
        match leave with
        | Relocation -> From_head
        | Departure -> (
            match Chain.next suspended.cursor with Some cursor -> From { suspended with cursor } | None -> Nowhere)
      else if precedes (key_of suspended.cursor) (key_of leaving) then From suspended
      else From_head

let settle_sweep_after_leave vll resumption =
  (match resumption with
  | From suspended when vll.queued > suspended.blocked_before ->
      vll.suspended_sweep <- Some suspended;
      vll.departed_since_sweep <- true
  | From _ | Nowhere ->
      vll.suspended_sweep <- None;
      vll.departed_since_sweep <- false
  | From_head ->
      vll.suspended_sweep <- None;
      vll.departed_since_sweep <- vll.queued > 0);
  if Option.is_none vll.suspended_sweep then Scratch.reset vll.scratch

let admit vll ~proposal access payload ~anchor_at_tail : admitted =
  let rec place successor = function
    | None -> Some successor
    | Some node ->
        let later = Chain.value node in
        if not (precedes proposal later.key) then Some successor
        else if later.phase = Granted && Access.conflicts later.access access then None
        else place (Some node) (Chain.previous node)
  in
  let key, successor, phase =
    match place None (Chain.last vll.order) with
    | None ->
        let tail_key = anchor_at_tail () in
        if Option.fold ~none:false ~some:(fun tail -> not (precedes (key_of tail) tail_key)) (Chain.last vll.order) then
          invalid_arg "Vll.admit: the tail anchor must exceed every outstanding key";
        (tail_key, None, Queued)
    | Some successor -> (proposal, successor, if conflicts_before vll successor access ~own:None then Queued else Granted)
  in
  (match vll.suspended_sweep with
  | Some suspended when precedes key (key_of suspended.cursor) ->
      ignore (Scratch.mark vll.scratch access : bool);
      if phase = Queued then vll.suspended_sweep <- Some { suspended with blocked_before = suspended.blocked_before + 1 }
  | Some _ | None -> ());
  Occupancy.occupy vll.occupancy access;
  if phase = Queued then vll.queued <- vll.queued + 1;
  let id =
    Slots.insert_with vll.entries (fun id -> Chain.insert_before vll.order successor { id; key; access; phase; payload })
  in
  { id; key; granted = phase = Granted }

let advance vll id key =
  match Slots.find vll.entries id with
  | None -> Error Not_outstanding
  | Some node ->
      let entry = Chain.value node in
      if not (precedes entry.key key) then invalid_arg "Vll.advance: the target key must exceed the current key";
      let resumption = resumption_after vll node Relocation in
      let rec place successor = function
        | Some later when precedes key (key_of later) -> place (Some later) (Chain.previous later)
        | Some _ | None -> successor
      in
      let successor = place None (Chain.last vll.order) in
      let phase = if conflicts_before vll successor entry.access ~own:(Some entry.access) then Queued else Granted in
      (match (entry.phase, phase) with
      | Queued, Granted -> vll.queued <- vll.queued - 1
      | Granted, Queued -> vll.queued <- vll.queued + 1
      | Queued, Queued | Granted, Granted -> ());
      Chain.move_before vll.order node successor;
      entry.key <- key;
      entry.phase <- phase;
      let unblocked =
        match grant_queued_head vll with
        | Some head when not (Registration_id.equal head id) -> Some head
        | Some _ | None -> None
      in
      settle_sweep_after_leave vll resumption;
      Ok ({ granted = entry.phase = Granted; unblocked } : advanced)

let depart vll id =
  match Slots.find vll.entries id with
  | None -> Error Not_outstanding
  | Some node ->
      let entry = Chain.value node in
      let resumption = resumption_after vll node Departure in
      Chain.remove vll.order node;
      ignore (Slots.remove vll.entries id : _ option);
      Occupancy.release vll.occupancy entry.access;
      if entry.phase = Queued then vll.queued <- vll.queued - 1;
      let granted = grant_queued_head vll in
      settle_sweep_after_leave vll resumption;
      Ok ({ key = entry.key; payload = entry.payload; granted } : _ departed)

let sweep vll ~budget =
  vll.departed_since_sweep <- false;
  let start, blocked_before =
    match vll.suspended_sweep with
    | Some suspended -> (Some suspended.cursor, suspended.blocked_before)
    | None -> (Chain.first vll.order, 0)
  in
  vll.suspended_sweep <- None;
  let rec scan cursor blocked_before scanned granted =
    match cursor with
    | Some node when scanned < budget && vll.queued > blocked_before ->
        let entry = Chain.value node in
        let contended = Scratch.mark vll.scratch entry.access in
        let blocked_before, granted =
          match entry.phase with
          | Granted -> (blocked_before, granted)
          | Queued when contended -> (blocked_before + 1, granted)
          | Queued ->
              grant vll entry;
              (blocked_before, entry.id :: granted)
        in
        scan (Chain.next node) blocked_before (scanned + 1) granted
    | Some _ | None -> (cursor, blocked_before, granted)
  in
  let cursor, blocked_before, granted = scan start blocked_before 0 [] in
  (match cursor with
  | Some cursor when vll.queued > blocked_before -> vll.suspended_sweep <- Some { cursor; blocked_before }
  | Some _ | None -> Scratch.reset vll.scratch);
  List.rev granted

let needs_sweep vll = vll.departed_since_sweep
let is_empty vll = Slots.is_empty vll.entries

let registration (entry : _ entry) : _ registration =
  { id = entry.id; key = entry.key; granted = entry.phase = Granted; payload = entry.payload; access = entry.access }

let find vll id = Option.map (fun node -> registration (Chain.value node)) (Slots.find vll.entries id)
let registrations vll = List.map registration (Chain.to_list vll.order)
let suspended_at vll = Option.map (fun suspended -> key_of suspended.cursor) vll.suspended_sweep
let is_vacant vll = Occupancy.is_vacant vll.occupancy

let check_invariants vll =
  let ensure holds invariant = if not holds then invalid_arg ("Vll.check_invariants: " ^ invariant) in
  let entries = Array.of_list (Chain.to_list vll.order) in
  let count = Array.length entries in
  let accesses_before position = List.init position (fun earlier -> entries.(earlier).access) in
  let blocked position = List.exists (Access.conflicts entries.(position).access) (accesses_before position) in
  let queued_before position = List.filter (fun earlier -> entries.(earlier).phase = Queued) (List.init position Fun.id) in
  ensure (count = Slots.length vll.entries) "the order links every outstanding registration";
  ensure
    (List.for_all (fun later -> precedes entries.(later - 1).key entries.(later).key) (List.init (max 0 (count - 1)) succ))
    "sort keys strictly increase along the order";
  ensure (count = 0 || entries.(0).phase = Granted) "the head is granted";
  ensure
    (List.for_all (fun position -> entries.(position).phase = Queued || not (blocked position)) (List.init count Fun.id))
    "a granted registration conflicts with no earlier outstanding one";
  ensure (List.length (queued_before count) = vll.queued) "the queued count matches the order";
  ensure
    (Occupancy.counts_exactly vll.occupancy (accesses_before count))
    "occupancy counts exactly the outstanding registrations";
  ensure ((not vll.departed_since_sweep) || vll.queued > 0) "a sweep is due only while a registration is queued";
  match vll.suspended_sweep with
  | None ->
      ensure (Scratch.is_clear vll.scratch) "no marks remain outside a suspended sweep";
      ensure
        (vll.departed_since_sweep || List.for_all blocked (queued_before count))
        "with no sweep due or suspended, every queued registration conflicts with an earlier one"
  | Some { cursor; blocked_before } ->
      let cursor_entry = Chain.value cursor in
      let scanned =
        List.length (List.filter (fun (entry : _ entry) -> precedes entry.key cursor_entry.key) (Array.to_list entries))
      in
      ensure (scanned < count && entries.(scanned) == cursor_entry) "a suspended sweep stops at an outstanding registration";
      ensure
        (Scratch.marks_exactly vll.scratch (accesses_before scanned))
        "a suspended sweep keeps exactly the marks of the registrations before its cursor";
      ensure
        (List.for_all blocked (queued_before scanned))
        "every queued registration before the cursor conflicts with an earlier one";
      ensure (List.length (queued_before scanned) = blocked_before) "the blocked count matches the queue before the cursor";
      ensure (vll.queued > blocked_before) "a suspended sweep leaves a queued registration at or after its cursor"
