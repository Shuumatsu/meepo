module Store = Meepo_storage.Store
module Value_kind = Meepo_storage.Value_kind

let result (outcome : _ Store.outcome) = outcome.result
let mutated (outcome : _ Store.outcome) = outcome.mutated

let () =
  let store = Store.create () in

  assert (result (Store.get store "text") = Ok None);
  assert (not (mutated (Store.get store "text")));
  assert (not (Store.present store "text"));

  assert (result (Store.set store ~key:"text" ~value:"hello") = Ok ());
  assert (mutated (Store.set store ~key:"text" ~value:"hello"));
  assert (Store.present store "text");
  assert (result (Store.get store "text") = Ok (Some "hello"));
  assert (result (Store.set store ~key:"text" ~value:"replaced") = Ok ());
  assert (result (Store.get store "text") = Ok (Some "replaced"));
  assert (result (Store.set store ~key:"empty" ~value:"") = Ok ());
  assert (result (Store.get store "empty") = Ok (Some ""));
  assert (result (Store.set store ~key:"binary" ~value:"a\000b") = Ok ());
  assert (result (Store.get store "binary") = Ok (Some "a\000b"));

  assert (result (Store.push store ~key:"queue" ~values:[ "a"; "b" ]) = Ok 2);
  assert (mutated (Store.push store ~key:"queue" ~values:[ "c" ]));
  assert (result (Store.push store ~key:"queue" ~values:[ "d" ]) = Ok 4);
  assert (result (Store.pop store "queue") = Ok (Some "a"));
  assert (mutated (Store.pop store "queue"));
  assert (result (Store.pop store "queue") = Ok (Some "c"));
  assert (result (Store.pop store "queue") = Ok (Some "d"));
  assert (not (Store.present store "queue"));
  assert (result (Store.pop store "queue") = Ok None);
  assert (not (mutated (Store.pop store "queue")));

  let empty_push = Store.push store ~key:"untouched" ~values:[] in
  assert (result empty_push = Ok 0);
  assert (not (mutated empty_push));
  assert (not (Store.present store "untouched"));

  assert (result (Store.delete store "text") = Ok true);
  assert (result (Store.delete store "text") = Ok false);
  assert (not (mutated (Store.delete store "text")));
  assert (result (Store.get store "text") = Ok None);

  assert (result (Store.push store ~key:"typed" ~values:[ "a" ]) = Ok 1);
  let wrong_kind = Store.get store "typed" in
  assert (result wrong_kind = Error (Store.Wrong_type { key = "typed"; expected = Value_kind.String; actual = List }));
  assert (not (mutated wrong_kind));
  assert (result (Store.pop store "binary") = Error (Store.Wrong_type { key = "binary"; expected = List; actual = String }));
  assert (
    result (Store.push store ~key:"binary" ~values:[ "a" ])
    = Error (Store.Wrong_type { key = "binary"; expected = List; actual = String }));
  assert (not (mutated (Store.push store ~key:"binary" ~values:[ "a" ])));

  assert (result (Store.set store ~key:"typed" ~value:"overwrites the list") = Ok ());
  assert (result (Store.get store "typed") = Ok (Some "overwrites the list"))
