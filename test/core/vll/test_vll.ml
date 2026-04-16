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

let admit vll proposal accesses payload =
  let admitted = Result.get_ok (Vll.admit vll ~proposal:(key proposal) (Vll.access vll accesses) payload) in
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

let a_granted_successor_rejects_an_earlier_proposal () =
  let vll = vll_with_a_bucket_per_hash [ 1; 2 ] in
  ignore (granted (admit vll 10 [ (1, write) ] 10));
  ignore (granted (admit vll 20 [ (2, write) ] 20));
  let result = Vll.admit vll ~proposal:(key 5) (Vll.access vll [ (1, read); (2, read) ]) 5 in
  Alcotest.(check (list (triple int bool int))) "only granted entries are registered" [ (10, true, 10); (20, true, 20) ] (queue vll);
  Alcotest.(check bool) "a successor reports its conflicting key" true
    (match result with Error (Vll.Granted_successor at) -> Sort_key.compare at (key 20) = 0 | Ok _ -> false)

let () =
  Alcotest.run "vll"
    [ ("order", [ Alcotest.test_case "a sweep grants a disjoint waiter" `Quick only_a_sweep_grants_a_queued_registration_behind_the_head;
                  Alcotest.test_case "a later grant rejects the proposal" `Quick a_granted_successor_rejects_an_earlier_proposal ]) ]
