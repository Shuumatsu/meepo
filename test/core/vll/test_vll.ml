module Vll = Meepo_core.Vll
module Sort_key = Vll.Sort_key
module Id = Vll.Registration_id

let read = Vll.Mode.Shared
let write = Vll.Mode.Exclusive
let key = Sort_key.of_int
let id = Alcotest.testable Id.pp Id.equal

let vll_with_a_bucket_per_hash hashes =
  let vll = Vll.create ~bucket_bits:10 in
  let buckets = List.sort_uniq Int.compare (List.map (Vll.bucket vll) hashes) in
  Alcotest.(check int) "every hash of the scenario has its own bucket" (List.length hashes) (List.length buckets);
  vll

let tail_key_after vll proposal =
  let tail =
    List.fold_left (fun _ (registration : _ Vll.registration) -> Sort_key.to_int registration.key) 0 (Vll.registrations vll)
  in
  key (max proposal tail + 1)

let admit vll proposal accesses payload =
  let anchor = tail_key_after vll proposal in
  let admitted = Vll.admit vll ~proposal:(key proposal) (Vll.access vll accesses) payload ~anchor_at_tail:(fun () -> anchor) in
  Vll.check_invariants vll;
  admitted

let granted (admitted : Vll.admitted) =
  Alcotest.(check bool) "granted on admission" true admitted.granted;
  admitted.id

let queued (admitted : Vll.admitted) =
  Alcotest.(check bool) "queued on admission" false admitted.granted;
  admitted.id

let depart vll registration =
  let departed = Result.get_ok (Vll.depart vll registration) in
  Vll.check_invariants vll;
  departed

let sweep vll budget =
  let granted = Vll.sweep vll ~budget in
  Vll.check_invariants vll;
  granted

let queue vll =
  List.map
    (fun (registration : _ Vll.registration) -> (Sort_key.to_int registration.key, registration.granted, registration.payload))
    (Vll.registrations vll)

let queue_of payload = Alcotest.(list (triple int bool payload))

let only_a_sweep_grants_a_queued_registration_behind_the_head () =
  let x, y, z = (1, 2, 3) in
  let vll = vll_with_a_bucket_per_hash [ x; y; z ] in
  let a = granted (admit vll 1 [ (x, read); (y, read); (x, write) ] 'A') in
  let b = queued (admit vll 2 [ (y, read); (x, write) ] 'B') in
  Alcotest.(check (option id)) "B heads the order once A departs" (Some b) (depart vll a).granted;
  let c = queued (admit vll 3 [ (x, read) ] 'C') in
  let d = granted (admit vll 4 [ (y, read); (z, write) ] 'D') in
  Alcotest.(check (option id)) "D departs from the middle" None (depart vll d).granted;
  let e = queued (admit vll 5 [ (y, write) ] 'E') in
  Alcotest.(check (option id)) "C heads the order once B departs" (Some c) (depart vll b).granted;
  Alcotest.(check bool) "a sweep is due" true (Vll.needs_sweep vll);
  Alcotest.(check (list id)) "only C precedes E and they do not conflict" [ e ] (sweep vll max_int);
  Alcotest.(check bool) "no sweep is due" false (Vll.needs_sweep vll);
  Alcotest.check (queue_of Alcotest.char) "both remain granted" [ (3, true, 'C'); (5, true, 'E') ] (queue vll)

let a_conflict_with_a_granted_successor_anchors_at_the_tail () =
  let x, y, z = (1, 2, 3) in
  let vll = vll_with_a_bucket_per_hash [ x; y; z ] in
  ignore (granted (admit vll 10 [ (x, write) ] 10));
  ignore (granted (admit vll 20 [ (y, write) ] 20));
  ignore (granted (admit vll 30 [ (z, read) ] 30));
  let anchored = admit vll 5 [ (x, read); (y, read); (z, read) ] 5 in
  Alcotest.(check int) "anchored behind the tail" 31 (Sort_key.to_int anchored.key);
  Alcotest.(check bool) "queued behind the writers" false anchored.granted;
  Alcotest.(check bool)
    "the anchored reader blocks a later writer of z" false
    (Vll.grants_at_tail vll (Vll.access vll [ (z, write) ]));
  let middle = admit vll 25 [ (x, read); (z, read) ] 25 in
  Alcotest.(check int) "admitted in place among shared readers" 25 (Sort_key.to_int middle.key);
  Alcotest.(check bool) "queued behind the writer of x" false middle.granted;
  Alcotest.check (queue_of Alcotest.int) "the order"
    [ (10, true, 10); (20, true, 20); (25, false, 25); (30, true, 30); (31, false, 5) ]
    (queue vll)

let a_sweep_out_of_budget_resumes_at_its_cursor () =
  let x, y = (1, 2) in
  let vll = vll_with_a_bucket_per_hash [ x; y ] in
  let head = granted (admit vll 1 [ (x, write); (y, write) ] 1) in
  let first = queued (admit vll 2 [ (x, write) ] 2) in
  let second = queued (admit vll 3 [ (x, read) ] 3) in
  let third = queued (admit vll 4 [ (y, write) ] 4) in
  Alcotest.(check (option id)) "the new head is granted" (Some first) (depart vll head).granted;
  Alcotest.(check (list id)) "the budget ends before the grantable registration" [] (sweep vll 2);
  Alcotest.(check (option int)) "suspended at the third" (Some 4) (Option.map Sort_key.to_int (Vll.suspended_at vll));
  Alcotest.(check bool) "a suspended sweep alone does not ask for another" false (Vll.needs_sweep vll);
  Alcotest.(check (list id)) "resumed past the scanned prefix" [ third ] (sweep vll 2);
  Alcotest.(check (option int)) "finished" None (Option.map Sort_key.to_int (Vll.suspended_at vll));
  Alcotest.(check (option id)) "the reader follows the writer" (Some second) (depart vll first).granted

type step =
  | Admit of { back : int; accesses : (int * Vll.Mode.t) list }
  | Admit_at_tail of (int * Vll.Mode.t) list
  | Advance of { which : int; delta : int }
  | Depart of int
  | Depart_departed of int
  | Sweep of int
  | Grants_at_tail of (int * Vll.Mode.t) list

type entry = {
  id : Id.t;
  mutable key : int;
  accesses : (int * Vll.Mode.t) list;
  access : Vll.Access.t;
  mutable granted : bool;
  payload : int;
}

type resumption = From_head | Nowhere | From of int

type harness = {
  vll : int Vll.t;
  mutable entries : entry list;
  mutable departed_since_sweep : bool;
  mutable suspended_at : int option;
  mutable departed : Id.t list;
  mutable ceiling : int;
  mutable next_payload : int;
}

let fail = QCheck2.Test.fail_reportf
let ensure holds message = if not holds then fail "%s" message

let conflict harness left right =
  List.exists
    (fun (left_hash, left_mode) ->
      List.exists
        (fun (right_hash, right_mode) ->
          Vll.bucket harness.vll left_hash = Vll.bucket harness.vll right_hash && (left_mode = write || right_mode = write))
        right)
    left

let conflicts_with_any harness entries accesses = List.exists (fun entry -> conflict harness entry.accesses accesses) entries
let before harness position = List.filteri (fun earlier _ -> earlier < position) harness.entries
let from harness position = List.filteri (fun later _ -> later >= position) harness.entries
let blocked harness position = conflicts_with_any harness (before harness position) (List.nth harness.entries position).accesses
let queued_from harness position = List.exists (fun entry -> not entry.granted) (from harness position)
let position_of harness key = List.length (List.filter (fun entry -> entry.key < key) harness.entries)
let has_key harness key = List.exists (fun entry -> entry.key = key) harness.entries

let insert harness entry =
  let earlier, later = List.partition (fun other -> other.key < entry.key) harness.entries in
  harness.entries <- earlier @ (entry :: later)

let resumption_after harness leaving ~departs =
  match harness.suspended_at with
  | None -> From_head
  | Some cursor ->
      if leaving > cursor then From cursor
      else if leaving = cursor && departs then
        match List.nth_opt harness.entries (position_of harness cursor + 1) with Some next -> From next.key | None -> Nowhere
      else From_head

let settle_after_leave harness resumption =
  match resumption with
  | From cursor when queued_from harness (position_of harness cursor) ->
      harness.suspended_at <- Some cursor;
      harness.departed_since_sweep <- true
  | From _ | Nowhere ->
      harness.suspended_at <- None;
      harness.departed_since_sweep <- false
  | From_head ->
      harness.suspended_at <- None;
      harness.departed_since_sweep <- queued_from harness 0

let grant_queued_head harness =
  match harness.entries with
  | head :: _ when not head.granted ->
      head.granted <- true;
      Some head.id
  | _ :: _ | [] -> None

let admit_checked harness proposal accesses =
  harness.ceiling <- max harness.ceiling (proposal + 1);
  let payload = harness.next_payload in
  harness.next_payload <- payload + 1;
  let suffix_conflict =
    List.exists (fun later -> later.key > proposal && later.granted && conflict harness later.accesses accesses) harness.entries
  in
  let anchor = harness.ceiling in
  let expected_key, expected_granted =
    if suffix_conflict then begin
      harness.ceiling <- anchor + 1;
      (anchor, false)
    end
    else
      (proposal, not (conflicts_with_any harness (List.filter (fun earlier -> earlier.key < proposal) harness.entries) accesses))
  in
  let access = Vll.access harness.vll accesses in
  let admitted = Vll.admit harness.vll ~proposal:(key proposal) access payload ~anchor_at_tail:(fun () -> key anchor) in
  ensure (Sort_key.to_int admitted.key = expected_key) "the admitted key follows the model";
  ensure (admitted.granted = expected_granted) "the admitted phase follows the model";
  insert harness { id = admitted.id; key = expected_key; accesses; access; granted = expected_granted; payload };
  admitted

let advance_checked harness position target =
  harness.ceiling <- max harness.ceiling (target + 1);
  let entry = List.nth harness.entries position in
  let resumption = resumption_after harness entry.key ~departs:false in
  harness.entries <- List.filter (fun other -> other != entry) harness.entries;
  entry.key <- target;
  entry.granted <-
    not (conflicts_with_any harness (List.filter (fun earlier -> earlier.key < target) harness.entries) entry.accesses);
  insert harness entry;
  let expected_unblocked =
    match grant_queued_head harness with Some head when not (Id.equal head entry.id) -> Some head | Some _ | None -> None
  in
  settle_after_leave harness resumption;
  match Vll.advance harness.vll entry.id (key target) with
  | Error Vll.Not_outstanding -> fail "an outstanding registration advances"
  | Ok advanced ->
      ensure (advanced.granted = entry.granted) "the phase after advancing follows the model";
      ensure (Option.equal Id.equal advanced.unblocked expected_unblocked) "advancing grants only a queued new head"

let depart_checked harness position =
  let entry = List.nth harness.entries position in
  let resumption = resumption_after harness entry.key ~departs:true in
  harness.entries <- List.filter (fun other -> other != entry) harness.entries;
  match Vll.depart harness.vll entry.id with
  | Error Vll.Not_outstanding -> fail "an outstanding registration departs"
  | Ok departed ->
      ensure
        (departed.payload = entry.payload && Sort_key.to_int departed.key = entry.key)
        "the departed registration is the one named";
      ensure (Option.equal Id.equal departed.granted (grant_queued_head harness)) "a departure grants only a queued new head";
      settle_after_leave harness resumption;
      harness.departed <- entry.id :: harness.departed

let depart_stale harness stale =
  ensure (Vll.depart harness.vll stale = Error Vll.Not_outstanding) "a departed registration does not depart again";
  ensure
    (Vll.advance harness.vll stale (key (harness.ceiling + 10)) = Error Vll.Not_outstanding)
    "a departed registration does not advance";
  ensure (Option.is_none (Vll.find harness.vll stale)) "a departed registration is not found"

let sweep_checked harness budget =
  harness.departed_since_sweep <- false;
  let start = match harness.suspended_at with Some cursor -> position_of harness cursor | None -> 0 in
  harness.suspended_at <- None;
  let rec scan position expected =
    if position < List.length harness.entries && position - start < budget && queued_from harness position then begin
      let entry = List.nth harness.entries position in
      if (not entry.granted) && not (blocked harness position) then begin
        entry.granted <- true;
        scan (position + 1) (entry.id :: expected)
      end
      else scan (position + 1) expected
    end
    else (position, List.rev expected)
  in
  let position, expected = scan start [] in
  harness.suspended_at <-
    (match List.nth_opt harness.entries position with
    | Some next when queued_from harness position -> Some next.key
    | Some _ | None -> None);
  ensure
    (List.equal Id.equal (Vll.sweep harness.vll ~budget) expected)
    "a sweep grants, in key order, the queued registrations no earlier one blocks"

let check harness =
  Vll.check_invariants harness.vll;
  let actual = Vll.registrations harness.vll in
  ensure
    (List.compare_lengths actual harness.entries = 0
    && List.for_all2
         (fun (registration : _ Vll.registration) (entry : entry) ->
           Id.equal registration.id entry.id
           && Sort_key.to_int registration.key = entry.key
           && registration.granted = entry.granted && registration.payload = entry.payload
           && Vll.Access.equal registration.access entry.access)
         actual harness.entries)
    "the order follows the model";
  ensure (Vll.is_empty harness.vll = (harness.entries = [])) "emptiness follows the model";
  ensure (Vll.needs_sweep harness.vll = harness.departed_since_sweep) "a sweep is due exactly when the model says so";
  ensure
    (Option.map Sort_key.to_int (Vll.suspended_at harness.vll) = harness.suspended_at)
    "a suspended sweep stops where the model says";
  if (not harness.departed_since_sweep) && Option.is_none harness.suspended_at then
    List.iteri
      (fun position entry -> ensure (entry.granted || blocked harness position) "a queued registration left unswept is blocked")
      harness.entries;
  List.iter
    (fun entry -> ensure (Option.is_some (Vll.find harness.vll entry.id)) "every outstanding registration is found")
    harness.entries

let run harness step =
  (match step with
  | Admit { back; accesses } ->
      let proposal = max 0 (harness.ceiling + 3 - back) in
      if not (has_key harness proposal) then ignore (admit_checked harness proposal accesses : Vll.admitted)
  | Admit_at_tail accesses ->
      let grantable = Vll.grants_at_tail harness.vll (Vll.access harness.vll accesses) in
      let proposal = harness.ceiling in
      let admitted = admit_checked harness proposal accesses in
      ensure
        (Sort_key.to_int admitted.key = proposal && admitted.granted = grantable)
        "an admission at the tail is granted exactly when the tail grants it"
  | Advance { which; delta } ->
      if harness.entries <> [] then begin
        let position = which mod List.length harness.entries in
        let target = (List.nth harness.entries position).key + delta in
        if not (has_key harness target) then advance_checked harness position target
      end
  | Depart which -> if harness.entries <> [] then depart_checked harness (which mod List.length harness.entries)
  | Depart_departed which ->
      if harness.departed <> [] then depart_stale harness (List.nth harness.departed (which mod List.length harness.departed))
  | Sweep budget -> sweep_checked harness budget
  | Grants_at_tail accesses ->
      ensure
        (Vll.grants_at_tail harness.vll (Vll.access harness.vll accesses)
        = not (conflicts_with_any harness harness.entries accesses))
        "granting at the tail compares with every outstanding registration");
  check harness

let follows_the_model bucket_bits (steps, departures) =
  let harness =
    {
      vll = Vll.create ~bucket_bits;
      entries = [];
      departed_since_sweep = false;
      suspended_at = None;
      departed = [];
      ceiling = 0;
      next_payload = 0;
    }
  in
  List.iter (run harness) steps;
  let rec depart_all = function
    | which :: rest when harness.entries <> [] ->
        depart_checked harness (which mod List.length harness.entries);
        check harness;
        depart_all rest
    | _ :: _ | [] -> ()
  in
  depart_all (List.init (List.length harness.entries) (fun turn -> List.nth departures (turn mod List.length departures)));
  ensure (not (Vll.needs_sweep harness.vll)) "nothing is left to sweep";
  ensure (Vll.is_vacant harness.vll) "occupancy returns to zero";
  true

let steps =
  let open QCheck2.Gen in
  let accesses = list_size (int_range 0 6) (pair (int_range 0 5) (oneof_list [ read; write ])) in
  let budget = oneof [ return 0; return 1; int_range 2 5; return max_int ] in
  let step =
    oneof_weighted
      [
        (6, map2 (fun back accesses -> Admit { back; accesses }) (int_range 0 39) accesses);
        (3, map (fun accesses -> Admit_at_tail accesses) accesses);
        (3, map2 (fun which delta -> Advance { which; delta }) nat (int_range 1 29));
        (5, map (fun which -> Depart which) nat);
        (1, map (fun which -> Depart_departed which) nat);
        (2, map (fun budget -> Sweep budget) budget);
        (1, map (fun accesses -> Grants_at_tail accesses) accesses);
      ]
  in
  pair (list_size (int_range 0 120) step) (list_size (int_range 1 8) nat)

let model_property name bucket_bits =
  QCheck_alcotest.to_alcotest (QCheck2.Test.make ~count:400 ~name steps (follows_the_model bucket_bits))

let () =
  Alcotest.run "vll"
    [
      ( "scenarios",
        [
          Alcotest.test_case "only a sweep grants a queued registration behind the head" `Quick
            only_a_sweep_grants_a_queued_registration_behind_the_head;
          Alcotest.test_case "a conflict with a granted successor anchors at the tail" `Quick
            a_conflict_with_a_granted_successor_anchors_at_the_tail;
          Alcotest.test_case "a sweep out of budget resumes at its cursor" `Quick a_sweep_out_of_budget_resumes_at_its_cursor;
        ] );
      ( "model",
        [
          model_property "a single-bucket vll follows the model" 0;
          model_property "a two-bucket vll follows the model" 1;
          model_property "a many-bucket vll follows the model" 10;
        ] );
    ]
