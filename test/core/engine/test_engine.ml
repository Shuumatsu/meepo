module Engine = Meepo_core.Engine
module Unit = Engine.Unit

let wrong_type = Alcotest.testable (fun formatter Engine.Wrong_type -> Format.pp_print_string formatter "Wrong_type") ( = )
let value = Alcotest.(result (option string) wrong_type)
let length = Alcotest.(result int wrong_type)
let run = Engine.submit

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

let () = Alcotest.run "engine" [ ("one shard", [ Alcotest.test_case "execute units in call order" `Quick a_single_core_executes_a_unit_at_once_in_call_order;
      Alcotest.test_case "lists pop in push order" `Quick a_list_pops_in_push_order_and_guards_its_type ]) ]
