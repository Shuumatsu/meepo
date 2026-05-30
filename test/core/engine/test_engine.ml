module Engine = Meepo_core.Engine
module Simulated = Meepo_simulated
module Unit = Engine.Unit

let wrong_type = Alcotest.testable (fun formatter Engine.Wrong_type -> Format.pp_print_string formatter "Wrong_type") ( = )
let value = Alcotest.(result (option string) wrong_type)
let length = Alcotest.(result int wrong_type)
let unwoken () = ()
let at_once = function Engine.Ready result -> result | Engine.Pending _ -> Alcotest.fail "the unit should complete at once"
let pending = function Engine.Pending handle -> handle | Engine.Ready _ -> Alcotest.fail "the unit should stay pending"
let run engine unit = at_once (Engine.submit engine ~wake:unwoken unit)
let key_on ~cores shard name = Simulated.key_on ~cores ~shard name

let kinds cores ~from ~to_ =
  let rec collect kinds =
    match Simulated.deliver cores ~from ~to_ with Some kind -> collect (kind :: kinds) | None -> List.rev kinds
  in
  collect []

let at_rest cores = Alcotest.(check bool) "every core comes to rest" true (Simulated.are_quiescent cores)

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

let a_unit_on_another_shard_takes_one_round_trip () =
  let cores = Simulated.create 2 in
  let key = key_on ~cores:2 1 "remote" in
  let wakes = ref 0 in
  let handle = pending (Engine.submit (Simulated.engine cores 0) ~wake:(fun () -> incr wakes) (Unit.set key "value")) in
  Alcotest.(check bool) "the request is on its way" true (kinds cores ~from:0 ~to_:1 = [ Execute ]);
  Alcotest.(check bool) "nothing completes before the report" true (Option.is_none (Engine.Handle.poll handle));
  Alcotest.(check bool) "the report comes back" true (kinds cores ~from:1 ~to_:0 = [ Executed ]);
  Alcotest.(check int) "the report wakes the handle" 1 !wakes;
  Alcotest.(check (option unit)) "the unit completes" (Some ()) (Engine.Handle.poll handle);
  Alcotest.check value "the owning shard holds the value" (Ok (Some "value")) (run (Simulated.engine cores 1) (Unit.get key));
  at_rest cores

let a_unit_across_shards_is_atomic () =
  let cores = Simulated.create 3 in
  let left, right = (key_on ~cores:3 1 "left", key_on ~cores:3 2 "right") in
  let transfer =
    pending
      (Engine.submit (Simulated.engine cores 0) ~wake:unwoken Unit.(both (both (set left "new") (set right "new")) (get left)))
  in
  Alcotest.(check bool) "the left part is admitted" true (kinds cores ~from:0 ~to_:1 = [ Admit ]);
  let reader_of shard key = pending (Engine.submit (Simulated.engine cores shard) ~wake:unwoken (Unit.get key)) in
  let left_reader = reader_of 1 left in
  Alcotest.(check bool) "a reader of a locked key waits" true (Option.is_none (Engine.Handle.poll left_reader));
  Alcotest.check value "the unlocked shard still serves the old value" (Ok None)
    (run (Simulated.engine cores 2) (Unit.get right));
  Simulated.settle cores;
  Alcotest.(check bool) "the unit answers in call order" true (Engine.Handle.poll transfer = Some (((), ()), Ok (Some "new")));
  Alcotest.(check (option value)) "the waiting reader sees the write" (Some (Ok (Some "new"))) (Engine.Handle.poll left_reader);
  Alcotest.check value "both shards hold the write" (Ok (Some "new")) (run (Simulated.engine cores 2) (Unit.get right));
  at_rest cores

let a_read_only_unit_across_shards_reads_at_the_lock_point () =
  let cores = Simulated.create 3 in
  let left, right = (key_on ~cores:3 1 "left", key_on ~cores:3 2 "right") in
  run (Simulated.engine cores 1) (Unit.set left "l");
  run (Simulated.engine cores 2) (Unit.set right "r");
  let reads = pending (Engine.submit (Simulated.engine cores 0) ~wake:unwoken Unit.(all [ get right; get left; get right ])) in
  Simulated.settle cores;
  Alcotest.(check (option (list value)))
    "reads come back in call order"
    (Some [ Ok (Some "r"); Ok (Some "l"); Ok (Some "r") ])
    (Engine.Handle.poll reads);
  at_rest cores

let a_handoff_beats_a_cancel_that_crosses_it () =
  let recorder = Engine.Recorder.create () in
  let cores = Simulated.create ~recorder 2 in
  let key = key_on ~cores:2 1 "queue" in
  let waiter = pending (Engine.pop_front_or_wait (Simulated.engine cores 0) ~wake:unwoken key) in
  Alcotest.(check bool) "not a waiter before the shard enqueues it" false (Engine.Handle.is_waiter waiter);
  Simulated.settle cores;
  Alcotest.(check bool) "a waiter once the shard reports back" true (Engine.Handle.is_waiter waiter);
  Alcotest.check length "the owning shard appends" (Ok 1) (run (Simulated.engine cores 1) (Unit.push_back key [ "element" ]));
  Engine.Handle.cancel_wait waiter;
  Simulated.settle cores;
  Alcotest.(check (option value)) "the element handed off first wins" (Some (Ok (Some "element"))) (Engine.Handle.poll waiter);
  at_rest cores;
  let missed = List.exists (fun (event : Engine.Event.t) -> event.kind = Cancel_missed) (Engine.Recorder.take recorder) in
  Alcotest.(check bool) "the cancel finds no waiter" true missed

let a_cancel_requested_before_the_wait_begins_still_ends_it () =
  let cores = Simulated.create 2 in
  let key = key_on ~cores:2 1 "queue" in
  let waiter = pending (Engine.pop_front_or_wait (Simulated.engine cores 0) ~wake:unwoken key) in
  Engine.Handle.cancel_wait waiter;
  Simulated.settle cores;
  Alcotest.(check (option value)) "the wait ends empty" (Some (Ok None)) (Engine.Handle.poll waiter);
  at_rest cores

let an_abandoned_unit_runs_to_completion () =
  let cores = Simulated.create 2 in
  let key = key_on ~cores:2 1 "remote" in
  Engine.Handle.abandon (pending (Engine.submit (Simulated.engine cores 0) ~wake:unwoken (Unit.set key "value")));
  let waiter = pending (Engine.pop_front_or_wait (Simulated.engine cores 0) ~wake:unwoken (key_on ~cores:2 1 "queue")) in
  Simulated.settle cores;
  Engine.Handle.abandon waiter;
  Simulated.settle cores;
  at_rest cores;
  Alcotest.check value "the write happened" (Ok (Some "value")) (run (Simulated.engine cores 1) (Unit.get key))

let contending_units_across_shards_all_complete () =
  let cores = Simulated.create ~bucket_bits:1 3 in
  let keys =
    List.concat_map (fun shard -> List.init 3 (fun index -> key_on ~cores:3 shard (Printf.sprintf "k%d" index))) [ 0; 1; 2 ]
  in
  let handles =
    List.concat_map
      (fun core ->
        List.filter_map
          (fun round ->
            Simulated.advance_clock cores core ~micros:(round + core);
            let rotated = List.filteri (fun position _ -> (position + round + core) mod 2 = 0) keys in
            let unit = Unit.all (List.map (fun key -> Unit.map ignore (Unit.push_back key [ string_of_int core ])) rotated) in
            match Engine.submit (Simulated.engine cores core) ~wake:unwoken unit with
            | Ready _ -> None
            | Pending handle -> Some handle)
          [ 0; 1; 2; 3 ])
      [ 0; 1; 2 ]
  in
  Simulated.settle cores;
  Alcotest.(check bool)
    "every contending unit completes" true
    (List.for_all (fun handle -> Option.is_some (Engine.Handle.poll handle)) handles);
  at_rest cores;
  let total =
    List.fold_left
      (fun total key ->
        let shard = Meepo_core.Cores.Core_id.to_int (Engine.shard_of key ~cores:3) in
        match run (Simulated.engine cores shard) (Unit.push_back key []) with Ok held -> total + held | Error _ -> total)
      0 keys
  in
  Alcotest.(check int) "every push of every unit landed exactly once" (3 * ((2 * 5) + (2 * 4))) total

let () =
  Alcotest.run "engine"
    [
      ( "one shard",
        [
          Alcotest.test_case "a single core executes a unit at once in call order" `Quick
            a_single_core_executes_a_unit_at_once_in_call_order;
          Alcotest.test_case "a list pops in push order and guards its type" `Quick
            a_list_pops_in_push_order_and_guards_its_type;
          Alcotest.test_case "a waiter takes the first element of a created list" `Quick
            a_waiter_takes_the_first_element_of_a_created_list;
          Alcotest.test_case "waiters are served in arrival order and a cancelled one is skipped" `Quick
            waiters_are_served_in_arrival_order_and_a_cancelled_one_is_skipped;
        ] );
      ( "across shards",
        [
          Alcotest.test_case "a unit on another shard takes one round trip" `Quick a_unit_on_another_shard_takes_one_round_trip;
          Alcotest.test_case "a unit across shards is atomic" `Quick a_unit_across_shards_is_atomic;
          Alcotest.test_case "a read-only unit across shards reads at the lock point" `Quick
            a_read_only_unit_across_shards_reads_at_the_lock_point;
          Alcotest.test_case "a handoff beats a cancel that crosses it" `Quick a_handoff_beats_a_cancel_that_crosses_it;
          Alcotest.test_case "a cancel requested before the wait begins still ends it" `Quick
            a_cancel_requested_before_the_wait_begins_still_ends_it;
          Alcotest.test_case "an abandoned unit runs to completion" `Quick an_abandoned_unit_runs_to_completion;
          Alcotest.test_case "contending units across shards all complete" `Quick contending_units_across_shards_all_complete;
        ] );
    ]
