module Error = Meepo_engine.Error
module Key_request = Meepo_engine.Key_request
module List_request = Meepo_engine.List_request
module Local_request = Meepo_engine.Local_request
module Router = Meepo_engine.Router
module Shard = Meepo_engine.Shard
module String_request = Meepo_engine.String_request
module Value_kind = Meepo_storage.Value_kind

let ok = function Ok value -> value | Error _ -> failwith "expected Ok"

let execute : type response. Shard.t -> response Local_request.t -> (response, Error.t) Stdlib.result =
 fun shard request ->
  match Shard.execute shard request with
  | Rejected _ -> failwith "request rejected"
  | Executed execution ->
      assert (execution.notifications = []);
      execution.outcome

let string request = Local_request.String request
let list request = Local_request.List request
let key request = Local_request.Key request

let () =
  let router = ok (Router.create ~shard_count:1) in
  let shard = ok (Shard.create ~router ~id:(List.hd (Router.shard_ids router))) in

  assert (execute shard (string (String_request.Get "text")) = Ok None);
  assert (execute shard (string (String_request.Set { key = "text"; value = "hello" })) = Ok ());
  assert (execute shard (string (String_request.Get "text")) = Ok (Some "hello"));
  assert (execute shard (string (String_request.Set { key = "text"; value = "replaced" })) = Ok ());
  assert (execute shard (string (String_request.Get "text")) = Ok (Some "replaced"));
  assert (execute shard (string (String_request.Set { key = "empty"; value = "" })) = Ok ());
  assert (execute shard (string (String_request.Get "empty")) = Ok (Some ""));
  assert (execute shard (string (String_request.Set { key = "binary"; value = "a\000b" })) = Ok ());
  assert (execute shard (string (String_request.Get "binary")) = Ok (Some "a\000b"));

  assert (execute shard (list (List_request.Push { key = "queue"; values = [ "a"; "b" ] })) = Ok 2);
  assert (execute shard (list (List_request.Push { key = "queue"; values = [ "c" ] })) = Ok 3);
  assert (execute shard (list (List_request.Pop "queue")) = Ok (Some "a"));
  assert (execute shard (list (List_request.Pop "queue")) = Ok (Some "b"));
  assert (execute shard (list (List_request.Pop "queue")) = Ok (Some "c"));
  assert (execute shard (list (List_request.Pop "queue")) = Ok None);
  assert (execute shard (key (Key_request.Delete "queue")) = Ok false);

  assert (
    execute shard (list (List_request.Pop "text")) = Error (Error.Wrong_type { key = "text"; expected = List; actual = String }));
  assert (
    execute shard (list (List_request.Push { key = "text"; values = [ "a" ] }))
    = Error (Error.Wrong_type { key = "text"; expected = List; actual = String }));
  assert (execute shard (list (List_request.Push { key = "typed"; values = [ "a" ] })) = Ok 1);
  assert (
    execute shard (string (String_request.Get "typed"))
    = Error (Error.Wrong_type { key = "typed"; expected = Value_kind.String; actual = List }));
  assert (execute shard (string (String_request.Set { key = "typed"; value = "overwrites the list" })) = Ok ());
  assert (execute shard (string (String_request.Get "typed")) = Ok (Some "overwrites the list"));

  assert (execute shard (key (Key_request.Delete "text")) = Ok true);
  assert (execute shard (key (Key_request.Delete "text")) = Ok false);
  assert (execute shard (string (String_request.Get "text")) = Ok None)
