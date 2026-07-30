module Wire = Meepo_core.Redis.Wire
module Response = Wire.Response

let rec pp_response formatter : Response.t -> unit = function
  | Simple_string text -> Format.fprintf formatter "+%s" text
  | Simple_error { code; message } -> Format.fprintf formatter "-%s %s" code message
  | Integer value -> Format.fprintf formatter ":%d" value
  | Bulk_string bytes -> Format.fprintf formatter "%S" bytes
  | Null -> Format.pp_print_string formatter "_"
  | Array elements -> Format.fprintf formatter "[%a]" (Format.pp_print_list ~pp_sep:Format.pp_print_space pp_response) elements
  | Map pairs ->
      let pp_pair formatter (key, value) = Format.fprintf formatter "%a=%a" pp_response key pp_response value in
      Format.fprintf formatter "{%a}" (Format.pp_print_list ~pp_sep:Format.pp_print_space pp_pair) pairs

let response = Alcotest.testable pp_response ( = )
let ok = Response.Simple_string "OK"
let bulk bytes = Response.Bulk_string bytes

type client = { flow : Eio.Flow.two_way_ty Eio.Resource.t; replies : Eio.Buf_read.t }

let connect ~sw net address =
  let flow = (Eio.Net.connect ~sw net address :> Eio.Flow.two_way_ty Eio.Resource.t) in
  { flow; replies = Eio.Buf_read.of_flow flow ~max_size:(128 * 1024 * 1024) }

let send client requests =
  let wire = Buffer.create 256 in
  List.iter (Wire.Request.encode wire) requests;
  Eio.Flow.copy_string (Buffer.contents wire) client.flow

let rec receive client : Response.t =
  let line = Eio.Buf_read.line client.replies in
  let body = String.sub line 1 (String.length line - 1) in
  let several count = List.init count (fun _ -> receive client) in
  match line.[0] with
  | '+' -> Simple_string body
  | '-' ->
      let space = String.index body ' ' in
      Simple_error { code = String.sub body 0 space; message = String.sub body (space + 1) (String.length body - space - 1) }
  | ':' -> Integer (int_of_string body)
  | '_' -> Null
  | '$' ->
      let bytes = Eio.Buf_read.take (int_of_string body) client.replies in
      ignore (Eio.Buf_read.line client.replies : string);
      Bulk_string bytes
  | '*' -> Array (several (int_of_string body))
  | '%' ->
      Map
        (List.init (int_of_string body) (fun _ ->
             let key = receive client in
             (key, receive client)))
  | marker -> Alcotest.failf "unexpected reply marker %C" marker

let call client request =
  send client [ request ];
  receive client

let closed client = match Eio.Buf_read.at_end_of_input client.replies with closed -> closed | exception Eio.Io _ -> true

let with_server ~cores run () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let address, announce = Eio.Promise.create () in
  let config =
    {
      Meepo.Config.default with
      listen_address = `Tcp (Eio.Net.Ipaddr.V4.loopback, 0);
      cores;
      max_connections = 256;
      vll_bucket_bits = 4;
    }
  in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let error =
        Meepo.Server.run ~net ~domain_mgr:(Eio.Stdenv.domain_mgr env) ~clock:(Eio.Stdenv.mono_clock env)
          ~listening:(Eio.Promise.resolve announce) config
      in
      Alcotest.failf "the server stopped: %a" Meepo.Server.pp_error error);
  let address = Eio.Promise.await address in
  run ~clock:(Eio.Stdenv.clock env) ~connect:(fun () -> connect ~sw net address)

let a_pipeline_is_answered_in_request_order ~clock:_ ~connect =
  let client = connect () in
  let keys = List.init 200 (Printf.sprintf "key:%d") in
  send client (List.concat_map (fun key -> [ [ "SET"; key; "value of " ^ key ]; [ "GET"; key ] ]) keys);
  List.iter
    (fun key ->
      Alcotest.check response "stored" ok (receive client);
      Alcotest.check response "read back" (bulk ("value of " ^ key)) (receive client))
    keys;
  Alcotest.check response "counts the deleted keys" (Integer 200) (call client ("DEL" :: "missing" :: keys));
  Alcotest.check response "ping" (Simple_string "PONG") (call client [ "PING" ]);
  Alcotest.check response "ping with a message" (bulk "hello") (call client [ "ping"; "hello" ])

let commands_spanning_shards_answer_as_one ~clock:_ ~connect =
  let client = connect () in
  let keys = List.init 40 (Printf.sprintf "spread:%d") in
  Alcotest.check response "writes every pair" ok (call client ("MSET" :: List.concat_map (fun key -> [ key; "v:" ^ key ]) keys));
  Alcotest.check response "reads in key order"
    (Array (List.map (fun key -> bulk ("v:" ^ key)) keys @ [ Response.Null ]))
    (call client (("MGET" :: keys) @ [ "absent" ]));
  send client
    [
      [ "MULTI" ];
      [ "RPUSH"; "left"; "a"; "b" ];
      [ "LPOP"; "left" ];
      [ "GET"; "spread:7" ];
      [ "BLPOP"; "empty"; "0" ];
      [ "EXEC" ];
    ];
  Alcotest.(check (list response))
    "queues then executes atomically"
    [
      ok;
      Simple_string "QUEUED";
      Simple_string "QUEUED";
      Simple_string "QUEUED";
      Simple_string "QUEUED";
      Array [ Integer 2; bulk "a"; bulk "v:spread:7"; Null ];
    ]
    (List.init 6 (fun _ -> receive client));
  Alcotest.check response "a list is not a string"
    (Simple_error { code = "WRONGTYPE"; message = "Operation against a key holding the wrong kind of value" })
    (call client [ "GET"; "left" ]);
  Alcotest.check response "an unknown command is refused"
    (Simple_error { code = "ERR"; message = "unknown command 'nope'" })
    (call client [ "nope" ]);
  Alcotest.check response "exec needs multi"
    (Simple_error { code = "ERR"; message = "EXEC without MULTI" })
    (call client [ "EXEC" ])

let a_blocking_pop_waits_for_another_client ~clock ~connect =
  let waiter = connect () in
  let pusher = connect () in
  send waiter [ [ "BLPOP"; "jobs"; "0" ]; [ "PING" ] ];
  Eio.Time.sleep clock 0.05;
  Alcotest.check response "appends" (Integer 1) (call pusher [ "RPUSH"; "jobs"; "first" ]);
  Alcotest.check response "the waiter is handed the element" (Array [ bulk "jobs"; bulk "first" ]) (receive waiter);
  Alcotest.check response "and goes on with its pipeline" (Simple_string "PONG") (receive waiter);
  Alcotest.check response "nothing is left" Null (call pusher [ "LPOP"; "jobs" ]);
  Alcotest.check response "a timeout ends the wait empty" Null (call waiter [ "BLPOP"; "jobs"; "0.05" ])

let a_waiter_that_hangs_up_takes_nothing ~clock ~connect =
  let waiter = connect () in
  let pusher = connect () in
  send waiter [ [ "BLPOP"; "orphaned"; "0" ] ];
  Eio.Time.sleep clock 0.05;
  Eio.Flow.shutdown waiter.flow `Send;
  Alcotest.(check bool) "the server closes its side without replying" true (closed waiter);
  Alcotest.check response "appends" (Integer 1) (call pusher [ "RPUSH"; "orphaned"; "kept" ]);
  Alcotest.check response "the element is still there" (bulk "kept") (call pusher [ "LPOP"; "orphaned" ])

let a_malformed_request_is_answered_then_the_connection_closes ~clock:_ ~connect =
  let client = connect () in
  send client [ [ "PING" ] ];
  Eio.Flow.copy_string "PING\r\n" client.flow;
  Alcotest.check response "the frame before it is served" (Simple_string "PONG") (receive client);
  (match receive client with
  | Simple_error { code = "ERR"; _ } -> ()
  | other -> Alcotest.failf "expected a protocol error, got %a" pp_response other);
  Alcotest.(check bool) "closed" true (closed client)

let a_large_value_survives_the_round_trip ~clock:_ ~connect =
  let client = connect () in
  let value = String.init (3 * 1024 * 1024) (fun index -> Char.chr (index mod 251)) in
  Alcotest.check response "stored" ok (call client [ "SET"; "large"; value ]);
  send client (List.init 4 (fun _ -> [ "GET"; "large" ]));
  List.iter (fun _ -> Alcotest.(check bool) "read back whole" true (receive client = bulk value)) [ 1; 2; 3; 4 ]

let concurrent_clients_never_see_a_torn_pair ~clock:_ ~connect =
  let pairs = List.init 6 (fun pair -> (Printf.sprintf "pair:%d:left" pair, Printf.sprintf "pair:%d:right" pair)) in
  let client_rounds = 150 in
  let worker index () =
    let client = connect () in
    for round = 1 to client_rounds do
      let left, right = List.nth pairs ((index + round) mod List.length pairs) in
      let tag = Printf.sprintf "%d/%d" index round in
      if (index + round) mod 3 = 0 then begin
        send client [ [ "MULTI" ]; [ "SET"; left; tag ]; [ "SET"; right; tag ]; [ "EXEC" ] ];
        Alcotest.(check (list response))
          "a transaction writes the pair"
          [ ok; Simple_string "QUEUED"; Simple_string "QUEUED"; Array [ ok; ok ] ]
          (List.init 4 (fun _ -> receive client))
      end
      else if (index + round) mod 3 = 1 then
        Alcotest.check response "writes the pair" ok (call client [ "MSET"; left; tag; right; tag ])
      else
        match call client [ "MGET"; left; right ] with
        | Array [ seen_left; seen_right ] -> Alcotest.check response "both halves come from one write" seen_left seen_right
        | other -> Alcotest.failf "unexpected reply %a" pp_response other
    done
  in
  Eio.Fiber.all (List.init 12 worker);
  let client = connect () in
  List.iter
    (fun (left, right) ->
      match call client [ "MGET"; left; right ] with
      | Array [ seen_left; seen_right ] -> Alcotest.check response "the pair ends consistent" seen_left seen_right
      | other -> Alcotest.failf "unexpected reply %a" pp_response other)
    pairs

let producers_and_blocked_consumers_exchange_every_element_once ~clock:_ ~connect =
  let producers, consumers, per_producer = (4, 4, 100) in
  let consumed = ref [] in
  let producer index () =
    let client = connect () in
    for item = 1 to per_producer do
      match call client [ "RPUSH"; Printf.sprintf "queue:%d" (item mod 3); Printf.sprintf "%d:%d" index item ] with
      | Integer _ -> ()
      | other -> Alcotest.failf "unexpected reply %a" pp_response other
    done
  in
  let consumer index () =
    let client = connect () in
    for item = 1 to producers * per_producer / consumers do
      let queue = Printf.sprintf "queue:%d" ((item + index) mod 3) in
      let rec take () =
        match call client [ "BLPOP"; queue; "0.02" ] with
        | Array [ Bulk_string _; Bulk_string element ] -> consumed := element :: !consumed
        | Null -> (
            match call client [ "LPOP"; Printf.sprintf "queue:%d" ((item + index + 1) mod 3) ] with
            | Bulk_string element -> consumed := element :: !consumed
            | Null -> (
                match call client [ "LPOP"; Printf.sprintf "queue:%d" ((item + index + 2) mod 3) ] with
                | Bulk_string element -> consumed := element :: !consumed
                | _ -> take ())
            | other -> Alcotest.failf "unexpected reply %a" pp_response other)
        | other -> Alcotest.failf "unexpected reply %a" pp_response other
      in
      take ()
    done
  in
  Eio.Fiber.all (List.init producers producer @ List.init consumers consumer);
  let expected =
    List.concat
      (List.init producers (fun index -> List.init per_producer (fun item -> Printf.sprintf "%d:%d" index (item + 1))))
  in
  Alcotest.(check (list string))
    "every element is consumed exactly once" (List.sort String.compare expected) (List.sort String.compare !consumed)

let scenarios =
  [
    ("a pipeline is answered in request order", a_pipeline_is_answered_in_request_order);
    ("commands spanning shards answer as one", commands_spanning_shards_answer_as_one);
    ("a blocking pop waits for another client", a_blocking_pop_waits_for_another_client);
    ("a waiter that hangs up takes nothing", a_waiter_that_hangs_up_takes_nothing);
    ("a malformed request is answered then the connection closes", a_malformed_request_is_answered_then_the_connection_closes);
    ("a large value survives the round trip", a_large_value_survives_the_round_trip);
    ("concurrent clients never see a torn pair", concurrent_clients_never_see_a_torn_pair);
    ("producers and blocked consumers exchange every element once", producers_and_blocked_consumers_exchange_every_element_once);
  ]

let () =
  let on ~cores = List.map (fun (name, scenario) -> Alcotest.test_case name `Quick (with_server ~cores scenario)) scenarios in
  Alcotest.run "server" [ ("one core", on ~cores:1); ("three cores", on ~cores:3) ]
