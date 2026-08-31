module Command = Meepo_protocol.Command
module Reply = Meepo_protocol.Reply
module Resp = Meepo_protocol.Resp
module Resp_writer = Meepo_protocol.Resp_writer

let parse words = Command.parse (Resp.Array (List.map (fun word -> Resp.Bulk_string word) words))

let () =
  assert (parse [ "GET"; "k" ] = Ok (Command.Get "k"));
  assert (parse [ "get"; "k" ] = Ok (Command.Get "k"));
  assert (parse [ "GET" ] = Error (Command.Wrong_arity "get"));
  assert (parse [ "GET"; "k"; "extra" ] = Error (Command.Wrong_arity "get"));

  assert (parse [ "SET"; "k"; "v" ] = Ok (Command.Set { key = "k"; value = "v" }));
  assert (parse [ "SeT"; "k"; "" ] = Ok (Command.Set { key = "k"; value = "" }));
  assert (parse [ "SET"; "k"; "v"; "GET" ] = Error (Command.Wrong_arity "set"));
  assert (parse [ "SET"; "k"; "v"; "EX"; "60" ] = Error (Command.Wrong_arity "set"));
  assert (parse [ "SET"; "k" ] = Error (Command.Wrong_arity "set"));

  assert (parse [ "MGET"; "a"; "b" ] = Ok (Command.Get_many [ "a"; "b" ]));
  assert (parse [ "mget"; "a" ] = Ok (Command.Get_many [ "a" ]));
  assert (parse [ "MGET" ] = Error (Command.Wrong_arity "mget"));

  assert (parse [ "MSET"; "a"; "1"; "b"; "2" ] = Ok (Command.Set_many [ ("a", "1"); ("b", "2") ]));
  assert (parse [ "mset"; "a"; "1" ] = Ok (Command.Set_many [ ("a", "1") ]));
  assert (parse [ "MSET"; "a"; "1"; "b" ] = Error (Command.Wrong_arity "mset"));
  assert (parse [ "MSET" ] = Error (Command.Wrong_arity "mset"));

  assert (parse [ "DEL"; "a"; "b" ] = Ok (Command.Del [ "a"; "b" ]));
  assert (parse [ "DEL" ] = Error (Command.Wrong_arity "del"));

  assert (parse [ "RPUSH"; "k"; "a"; "b" ] = Ok (Command.Push { key = "k"; values = [ "a"; "b" ] }));
  assert (parse [ "rpush"; "k"; "a" ] = Ok (Command.Push { key = "k"; values = [ "a" ] }));
  assert (parse [ "RPUSH"; "k" ] = Error (Command.Wrong_arity "rpush"));
  assert (parse [ "LPUSH"; "k"; "a" ] = Error (Command.Unknown_command "lpush"));

  assert (parse [ "LPOP"; "k" ] = Ok (Command.Pop "k"));
  assert (parse [ "LPOP"; "k"; "2" ] = Error (Command.Wrong_arity "lpop"));
  assert (parse [ "RPOP"; "k" ] = Error (Command.Unknown_command "rpop"));

  assert (parse [ "BLPOP"; "k"; "0" ] = Ok (Command.Blocking_pop { key = "k"; timeout = Forever }));
  assert (parse [ "blpop"; "k"; "1.5" ] = Ok (Command.Blocking_pop { key = "k"; timeout = After_ms 1500L }));
  assert (parse [ "BLPOP"; "k"; "0.0001" ] = Ok (Command.Blocking_pop { key = "k"; timeout = Forever }));
  assert (parse [ "BLPOP"; "k"; "-1" ] = Error Command.Negative_timeout);
  assert (parse [ "BLPOP"; "k"; "abc" ] = Error Command.Invalid_timeout);
  assert (parse [ "BLPOP"; "k"; "nan" ] = Error Command.Invalid_timeout);
  assert (parse [ "BLPOP"; "k"; "inf" ] = Error Command.Invalid_timeout);
  assert (parse [ "BLPOP"; "k"; "1e999" ] = Error Command.Invalid_timeout);
  assert (parse [ "BLPOP"; "k"; " 1" ] = Error Command.Invalid_timeout);
  assert (parse [ "BLPOP"; "a"; "b"; "0" ] = Error (Command.Wrong_arity "blpop"));
  assert (parse [ "BLPOP"; "0" ] = Error (Command.Wrong_arity "blpop"));
  assert (parse [ "BRPOP"; "k"; "0" ] = Error (Command.Unknown_command "brpop"));

  assert (parse [ "MULTI" ] = Ok Command.Multi);
  assert (parse [ "exec" ] = Ok Command.Exec);
  assert (parse [ "DISCARD" ] = Ok Command.Discard);
  assert (parse [ "MULTI"; "x" ] = Error (Command.Wrong_arity "multi"));
  assert (parse [ "EXEC"; "x" ] = Error (Command.Wrong_arity "exec"));
  assert (parse [ "DISCARD"; "x" ] = Error (Command.Wrong_arity "discard"));

  assert (parse [ "PING" ] = Ok (Command.Ping None));
  assert (parse [ "ping"; "hi" ] = Ok (Command.Ping (Some "hi")));
  assert (parse [ "PING"; "a"; "b" ] = Error (Command.Wrong_arity "ping"));

  assert (parse [ "HELLO" ] = Ok (Command.Hello { protover = None }));
  assert (parse [ "hello"; "3" ] = Ok (Command.Hello { protover = Some 3 }));
  assert (parse [ "HELLO"; "2" ] = Error (Command.Unsupported_protocol 2));
  assert (parse [ "HELLO"; "4" ] = Error (Command.Unsupported_protocol 4));
  assert (parse [ "HELLO"; "x" ] = Error Command.Not_an_integer);
  assert (parse [ "HELLO"; "03" ] = Error Command.Not_an_integer);
  assert (parse [ "HELLO"; "+3" ] = Error Command.Not_an_integer);
  assert (parse [ "HELLO"; "3.0" ] = Error Command.Not_an_integer);
  assert (parse [ "HELLO"; "9223372036854775808" ] = Error Command.Not_an_integer);
  assert (parse [ "HELLO"; "9223372036854775807" ] = Error Command.Not_an_integer);
  assert (parse [ "HELLO"; "3"; "AUTH" ] = Error (Command.Wrong_arity "hello"));

  assert (parse [ "nope" ] = Error (Command.Unknown_command "nope"));
  assert (parse [] = Error Command.Malformed_request);
  assert (Command.parse (Resp.Integer 1L) = Error Command.Malformed_request);
  assert (Command.parse (Resp.Array [ Resp.Integer 1L ]) = Error Command.Malformed_request);

  assert (Command.error_message Command.Malformed_request = "ERR Protocol error: expected an array of bulk strings");
  assert (Command.error_message (Command.Unknown_command "nope") = "ERR unknown command 'nope'");
  assert (Command.error_message (Command.Wrong_arity "get") = "ERR wrong number of arguments for 'get' command");
  assert (Command.error_message Command.Not_an_integer = "ERR value is not an integer or out of range");
  assert (Command.error_message Command.Invalid_timeout = "ERR timeout is not a float or out of range");
  assert (Command.error_message Command.Negative_timeout = "ERR timeout is negative");
  assert (Command.error_message (Command.Unsupported_protocol 2) = "NOPROTO unsupported protocol version");
  assert (
    Command.error_message (Command.Unknown_command (String.make 200 'x')) = "ERR unknown command '" ^ String.make 128 'x' ^ "'");

  assert (
    Resp_writer.to_string (Reply.error (Command.error_message (Command.Unknown_command "a\r\n+OK")))
    = "-ERR unknown command 'a  +OK'\r\n")
