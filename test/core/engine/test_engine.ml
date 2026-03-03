module Engine = Meepo_core.Engine
module Unit = Engine.Unit

let wrong_type = Alcotest.testable (fun formatter Engine.Wrong_type -> Format.pp_print_string formatter "Wrong_type") ( = )
let value = Alcotest.(result (option string) wrong_type)
let length = Alcotest.(result int wrong_type)
let unwoken () = ()
let at_once = function Engine.Ready result -> result | Engine.Pending _ -> Alcotest.fail "the unit should complete at once"
let pending = function Engine.Pending handle -> handle | Engine.Ready _ -> Alcotest.fail "the unit should stay pending"
let run engine unit = at_once (Engine.submit engine ~wake:unwoken unit)
let a_single_core_executes_a_unit_at_once_in_call_order () =
  let engine = Engine.single_core () in
  let stored, (read, (deleted, (reread, deleted_again))) =
    run engine Unit.(both (set "key" "value") (both (get "key") (both (delete "key") (both (get "key") (delete "key")))))
  in
  Alcotest.(check unit) "stored" () stored;
  Alcotest.check value "reads its own write" (Ok (Some "value")) read;
  Alcotest.(check bool) "deletes the key" true deleted;
  Alcotest.check value "reads nothing after the delete" (Ok None) reread;
  Alcotest.(check bool) "deletes nothing twice" false deleted_again;
  Alcotest.(check bool) "at rest" true (Engine.is_quiescent engine)

let a_list_pops_in_push_order_and_guards_its_type () =
  let engine = Engine.single_core () in
  Alcotest.check length "appends" (Ok 3) (run engine (Unit.push_back "list" [ "a"; "b"; "c" ]));
  Alcotest.check value "a list is not a string" (Error Engine.Wrong_type) (run engine (Unit.get "list"));
  Alcotest.check value "pops the oldest" (Ok (Some "a")) (run engine (Unit.pop_front "list"));
  run engine (Unit.set "string" "value");
  Alcotest.check length "a string is not a list" (Error Engine.Wrong_type) (run engine (Unit.push_back "string" [ "x" ]));
  Alcotest.check value "a string does not pop" (Error Engine.Wrong_type) (run engine (Unit.pop_front "string"));
  Alcotest.(check (list value))
    "drains then vanishes" [ Ok (Some "b"); Ok (Some "c"); Ok None ]
    (run engine Unit.(all [ pop_front "list"; pop_front "list"; pop_front "list" ]));
  Alcotest.check value "an emptied list no longer holds the key" (Ok None) (run engine (Unit.get "list"))

let a_waiter_takes_the_first_element_of_a_created_list () =
  let engine = Engine.single_core () in
  let wakes = ref 0 in
  let waiter = pending (Engine.pop_front_or_wait engine ~wake:(fun () -> incr wakes) "queue") in
  Alcotest.(check bool) "waits on the empty list" true (Engine.Handle.is_waiter waiter);
  Alcotest.(check bool) "has no result yet" true (Option.is_none (Engine.Handle.poll waiter));
  let woken_while_waiting = !wakes in
  let pushed, own = run engine Unit.(both (push_back "queue" [ "first"; "second" ]) (pop_front "queue")) in
  Alcotest.check length "the list grows before anyone is handed an element" (Ok 2) pushed;
  Alcotest.check value "the pushing unit pops its own element first" (Ok (Some "first")) own;
  Alcotest.(check bool) "the handoff wakes the waiter" true (!wakes > woken_while_waiting);
  Alcotest.(check (option value))
    "the waiter is handed the next element" (Some (Ok (Some "second"))) (Engine.Handle.poll waiter);
  Alcotest.check value "nothing is left behind" (Ok None) (run engine (Unit.pop_front "queue"));
  Alcotest.(check bool) "at rest" true (Engine.is_quiescent engine)

let waiters_are_served_in_arrival_order_and_a_cancelled_one_is_skipped () =
  let engine = Engine.single_core () in
  let wait () = pending (Engine.pop_front_or_wait engine ~wake:unwoken "queue") in
  let first = wait () in
  let second = wait () in
  let third = wait () in
  Engine.Handle.cancel_wait second;
  Alcotest.(check (option value)) "a cancelled wait ends empty" (Some (Ok None)) (Engine.Handle.poll second);
  Alcotest.check length "appends" (Ok 2) (run engine (Unit.push_back "queue" [ "a"; "b" ]));
  Alcotest.(check (option value)) "the first waiter" (Some (Ok (Some "a"))) (Engine.Handle.poll first);
  Alcotest.(check (option value)) "the third waiter" (Some (Ok (Some "b"))) (Engine.Handle.poll third);
  Alcotest.(check bool) "at rest" true (Engine.is_quiescent engine)

let () = Alcotest.run "engine" [ ("one shard", [ Alcotest.test_case "execute units in call order" `Quick a_single_core_executes_a_unit_at_once_in_call_order;
      Alcotest.test_case "lists pop in push order" `Quick a_list_pops_in_push_order_and_guards_its_type;
      Alcotest.test_case "hand off a created list after the unit" `Quick a_waiter_takes_the_first_element_of_a_created_list;
      Alcotest.test_case "skip cancelled waiters" `Quick waiters_are_served_in_arrival_order_and_a_cancelled_one_is_skipped ]) ]
