open Meepo_core.Redis
module Name = Command.Name
module Error = Command.Error
module Request = Command.Request

let words text = List.filter (fun word -> word <> "") (String.split_on_char ' ' text)

let parse text =
  match words text with
  | [] -> Alcotest.fail "a request has at least a command name"
  | name :: arguments -> Request.parse ~name ~arguments

let error = Alcotest.testable (fun formatter error -> Format.pp_print_string formatter (Error.message error)) ( = )
let request = Alcotest.testable (fun formatter (_ : Request.t) -> Format.pp_print_string formatter "<request>") ( = )
let parsed = Alcotest.result request error
let command command = Ok (Request.Command command)

let names_are_recognised_case_insensitively () =
  let check label expected text = Alcotest.(check bool) label true (Name.parse text = expected) in
  check "lower" (Some Name.Get) "get";
  check "upper" (Some Name.Get) "GET";
  check "mixed" (Some Name.Get) "GeT";
  check "blpop" (Some Name.Pop_front_blocking) "blpop";
  check "empty" None "";
  check "longer" None "GETS";
  check "unsupported" None "SUBSCRIBE";
  check "oversized" None (String.make 64 'A')

let every_name_has_one_spelling () =
  Alcotest.(check (list string))
    "spellings"
    [ "get"; "set"; "mget"; "mset"; "del"; "rpush"; "lpop"; "blpop"; "multi"; "exec"; "discard"; "ping"; "hello" ]
    (List.map Name.canonical Name.all);
  List.iter
    (fun name ->
      Alcotest.(check bool) (Name.canonical name) true (Name.parse (String.uppercase_ascii (Name.canonical name)) = Some name))
    Name.all

let every_command_shape_parses () =
  Alcotest.check parsed "get" (command (Get { key = "k" })) (parse "GET k");
  Alcotest.check parsed "set" (command (Set { key = "k"; value = "v" })) (parse "set k v");
  Alcotest.check parsed "mget" (command (Get_many { keys = [ "a"; "b" ] })) (parse "MGET a b");
  Alcotest.check parsed "mset" (command (Set_many { pairs = [ ("a", "1"); ("b", "2") ] })) (parse "MSET a 1 b 2");
  Alcotest.check parsed "del" (command (Delete { keys = [ "a"; "b"; "c" ] })) (parse "DEL a b c");
  Alcotest.check parsed "rpush" (command (Push_back { key = "l"; elements = [ "x"; "y" ] })) (parse "RPUSH l x y");
  Alcotest.check parsed "lpop" (command (Pop_front { key = "l" })) (parse "LPOP l");
  Alcotest.check parsed "ping" (command (Ping { message = None })) (parse "PING");
  Alcotest.check parsed "ping with a message" (command (Ping { message = Some "hi" })) (parse "PING hi");
  Alcotest.check parsed "multi" (Ok (Request.Transaction Begin)) (parse "MULTI");
  Alcotest.check parsed "exec" (Ok (Request.Transaction Commit)) (parse "EXEC");
  Alcotest.check parsed "discard" (Ok (Request.Transaction Discard)) (parse "DISCARD")

let a_command_measures_its_payload () =
  let check label length (command : Command.t) =
    Alcotest.(check int) (label ^ " payload") length (Command.payload_length command)
  in
  check "get" 3 (Get { key = "key" });
  check "set" 8 (Set { key = "key"; value = "value" });
  check "mget" 3 (Get_many { keys = [ "a"; "bc" ] });
  check "mset" 6 (Set_many { pairs = [ ("a", "12"); ("b", "34") ] });
  check "del" 2 (Delete { keys = [ "a"; "b" ] });
  check "rpush" 4 (Push_back { key = "l"; elements = [ "x"; "yz" ] });
  check "lpop" 1 (Pop_front { key = "l" });
  check "blpop" 1 (Pop_front_blocking { key = "l"; timeout = Forever });
  check "ping" 2 (Ping { message = Some "hi" });
  check "bare ping" 0 (Ping { message = None });
  check "hello" 0 Hello

let wrong_argument_counts_are_reported () =
  List.iter
    (fun (text, name) -> Alcotest.check parsed text (Error (Error.Wrong_argument_count { command = name })) (parse text))
    [
      ("MGET", Name.Get_many);
      ("RPUSH k", Name.Push_back);
      ("RPUSH", Name.Push_back);
      ("GET a b", Name.Get);
      ("GET", Name.Get);
      ("SET a", Name.Set);
      ("DEL", Name.Delete);
      ("LPOP", Name.Pop_front);
      ("BLPOP list", Name.Pop_front_blocking);
      ("MULTI x", Name.Begin_transaction);
      ("EXEC x", Name.Commit_transaction);
      ("DISCARD x", Name.Discard_transaction);
      ("PING a b", Name.Ping);
      ("MSET a 1 b", Name.Set_many);
      ("MSET a", Name.Set_many);
      ("MSET", Name.Set_many);
    ];
  Alcotest.(check string)
    "text" "wrong number of arguments for 'mset' command"
    (Error.message (Wrong_argument_count { command = Name.Set_many }))

let an_unknown_command_is_escaped_and_truncated () =
  Alcotest.check parsed "unknown" (Error (Error.Unknown_command { name = "NOPE" })) (parse "NOPE a b");
  Alcotest.(check string) "line breaks" {|unknown command 'we\r\nird'|} (Error.message (Unknown_command { name = "we\r\nird" }));
  Alcotest.(check string) "quote" {|unknown command 'a\"'|} (Error.message (Unknown_command { name = "a\"" }));
  Alcotest.(check string)
    "truncated"
    ("unknown command '" ^ String.make 64 'x' ^ "'")
    (Error.message (Unknown_command { name = String.make 200 'x' }))

let blocking timeout = command (Pop_front_blocking { key = "list"; timeout })

let blocking_timeouts_parse () =
  List.iter
    (fun (text, timeout) -> Alcotest.check parsed text (blocking timeout) (parse ("BLPOP list " ^ text)))
    [
      ("0", Command.Blocking_timeout.Forever);
      ("0.0", Forever);
      ("-0", Forever);
      ("1.5", After { nanoseconds = 1_500_000_000 });
      ("2", After { nanoseconds = 2_000_000_000 });
      ("+2", After { nanoseconds = 2_000_000_000 });
      (".5", After { nanoseconds = 500_000_000 });
      ("5.", After { nanoseconds = 5_000_000_000 });
      ("1e-3", After { nanoseconds = 1_000_000 });
      ("1E3", After { nanoseconds = 1_000_000_000_000 });
      ("1e-10", After { nanoseconds = 0 });
      ("2e9", After { nanoseconds = 2_000_000_000_000_000_000 });
      ("4e9", Forever);
      ("1e19", Forever);
    ]

let bad_blocking_timeouts_are_rejected () =
  List.iter
    (fun (text, expected) -> Alcotest.check parsed text (Error expected) (parse ("BLPOP list " ^ text)))
    [
      ("-1", Error.Negative_timeout);
      ("-0.001", Negative_timeout);
      ("abc", Timeout_not_a_float);
      ("inf", Timeout_not_a_float);
      ("-inf", Timeout_not_a_float);
      ("nan", Timeout_not_a_float);
      ("1e999", Timeout_not_a_float);
      ("1e20", Timeout_not_a_float);
      ("0x10", Timeout_not_a_float);
      ("1_000", Timeout_not_a_float);
      (".", Timeout_not_a_float);
      ("1e", Timeout_not_a_float);
      ("e5", Timeout_not_a_float);
      ("1.5s", Timeout_not_a_float);
    ];
  Alcotest.check parsed "empty" (Error Error.Timeout_not_a_float) (Request.parse ~name:"BLPOP" ~arguments:[ "list"; "" ]);
  Alcotest.check parsed "padded" (Error Error.Timeout_not_a_float) (Request.parse ~name:"BLPOP" ~arguments:[ "list"; " 1" ])

let hello_accepts_only_resp3 () =
  Alcotest.check parsed "bare" (command Hello) (parse "HELLO");
  Alcotest.check parsed "version 3" (command Hello) (parse "HELLO 3");
  List.iter
    (fun version ->
      Alcotest.check parsed ("HELLO " ^ version) (Error Error.Unsupported_protocol_version) (parse ("HELLO " ^ version)))
    [ "2"; "1"; "4"; "x"; "3.0"; "+3"; "03" ]

let hello_rejects_options () =
  Alcotest.check parsed "option" (Error (Error.Unsupported_hello_option { option = "AUTH" })) (parse "HELLO 3 AUTH user pass");
  Alcotest.check parsed "version first" (Error Error.Unsupported_protocol_version) (parse "HELLO 2 AUTH user pass");
  Alcotest.(check string)
    "text" "Syntax error in HELLO option 'AUTH'"
    (Error.message (Unsupported_hello_option { option = "AUTH" }))

let errors_reply_with_their_code () =
  let reply error =
    let reply = Error.reply error in
    (reply.code, reply.message)
  in
  Alcotest.(check (pair string string))
    "version"
    ("NOPROTO", "unsupported protocol version")
    (reply Unsupported_protocol_version);
  Alcotest.(check (pair string string)) "timeout" ("ERR", "timeout is not a float or out of range") (reply Timeout_not_a_float);
  Alcotest.(check (pair string string)) "negative" ("ERR", "timeout is negative") (reply Negative_timeout);
  Alcotest.(check (pair string string)) "unknown" ("ERR", "unknown command 'x'") (reply (Unknown_command { name = "x" }))

let () =
  Alcotest.run "command"
    [
      ( "names",
        [
          Alcotest.test_case "names are recognised case-insensitively" `Quick names_are_recognised_case_insensitively;
          Alcotest.test_case "every name has one spelling" `Quick every_name_has_one_spelling;
        ] );
      ( "parsing",
        [
          Alcotest.test_case "every command shape parses" `Quick every_command_shape_parses;
          Alcotest.test_case "a command measures its payload" `Quick a_command_measures_its_payload;
          Alcotest.test_case "wrong argument counts are reported" `Quick wrong_argument_counts_are_reported;
          Alcotest.test_case "an unknown command is escaped and truncated" `Quick an_unknown_command_is_escaped_and_truncated;
          Alcotest.test_case "blocking timeouts parse" `Quick blocking_timeouts_parse;
          Alcotest.test_case "bad blocking timeouts are rejected" `Quick bad_blocking_timeouts_are_rejected;
          Alcotest.test_case "HELLO accepts only RESP3" `Quick hello_accepts_only_resp3;
          Alcotest.test_case "HELLO rejects options" `Quick hello_rejects_options;
          Alcotest.test_case "errors reply with their code" `Quick errors_reply_with_their_code;
        ] );
    ]
