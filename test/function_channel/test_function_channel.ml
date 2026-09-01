module Channel = Meepo_function_channel

let ok = function Ok value -> value | Error _ -> failwith "expected Ok"

let test_invalid_capacity () =
  match Channel.create ~capacity:(-1) with Error (Invalid_capacity -1) -> () | _ -> failwith "negative capacity was accepted"

let test_cross_domain () =
  Eio_main.run @@ fun env ->
  let sender, receiver = ok (Channel.create ~capacity:0) in
  Eio.Switch.run @@ fun sw ->
  let receiver_started, report_receiver = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
      Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) (fun () ->
          Eio.Promise.resolve report_receiver (Domain.self ());
          for _ = 1 to 4 do
            Channel.execute_one receiver
          done));

  let receiver_domain = Eio.Promise.await receiver_started in
  assert (receiver_domain <> Domain.self ());

  let payload = "captured" in
  assert (Channel.call sender (fun () -> (Domain.self (), payload ^ "-value")) = Ok (receiver_domain, "captured-value"));

  let pending = Channel.submit sender (fun () -> 42) in
  assert (Channel.await pending = Ok 42);

  (match Channel.call sender (fun () -> failwith "boom") with
  | Error (Callback_raised (Failure message)) -> assert (String.equal message "boom")
  | _ -> failwith "callback exception was not returned");

  assert (Channel.call sender (fun () -> "still-running") = Ok "still-running")

let () =
  test_invalid_capacity ();
  test_cross_domain ()
