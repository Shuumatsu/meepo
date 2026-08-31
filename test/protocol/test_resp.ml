module Reply = Meepo_protocol.Reply
module Resp = Meepo_protocol.Resp
module Resp_reader = Meepo_protocol.Resp_reader
module Resp_writer = Meepo_protocol.Resp_writer

let ok = function Ok value -> value | Error _ -> failwith "expected Ok"

let decode text =
  let reader = Resp_reader.create () in
  Resp_reader.feed reader text;
  match ok (Resp_reader.next reader) with Some value -> value | None -> failwith "expected a complete value"

let failing text =
  let reader = Resp_reader.create ~max_bulk_length:16 ~max_elements:4 () in
  Resp_reader.feed reader text;
  match Resp_reader.next reader with Error error -> error | Ok _ -> failwith "expected Error"

let () =
  assert (Resp_writer.to_string (Resp.Simple_string "OK") = "+OK\r\n");
  assert (Resp_writer.to_string (Resp.Simple_error "ERR bad") = "-ERR bad\r\n");
  assert (Resp_writer.to_string (Resp.Integer 42L) = ":42\r\n");
  assert (Resp_writer.to_string (Resp.Integer (-1L)) = ":-1\r\n");
  assert (Resp_writer.to_string (Resp.Bulk_string "hello") = "$5\r\nhello\r\n");
  assert (Resp_writer.to_string (Resp.Bulk_string "") = "$0\r\n\r\n");
  assert (Resp_writer.to_string (Resp.Bulk_string "a\000b") = "$3\r\na\000b\r\n");
  assert (Resp_writer.to_string Resp.Null = "_\r\n");
  assert (Resp_writer.to_string (Resp.Array []) = "*0\r\n");
  assert (Resp_writer.to_string (Resp.Array [ Resp.Integer 1L; Resp.Array [ Resp.Null ] ]) = "*2\r\n:1\r\n*1\r\n_\r\n");
  assert (Resp_writer.to_string (Resp.Map [ (Resp.Bulk_string "proto", Resp.Integer 3L) ]) = "%1\r\n$5\r\nproto\r\n:3\r\n");
  assert (Resp_writer.to_string (Resp.Simple_error "ERR bad\r\n+OK") = "-ERR bad  +OK\r\n");

  let samples =
    [
      Resp.Simple_string "OK";
      Resp.Simple_error "ERR bad";
      Resp.Integer 0L;
      Resp.Integer Int64.min_int;
      Resp.Integer Int64.max_int;
      Resp.Bulk_string "";
      Resp.Bulk_string "a\000b";
      Resp.Null;
      Resp.Array [];
      Resp.Array [ Resp.Bulk_string "x"; Resp.Null; Resp.Array [ Resp.Integer 7L ] ];
      Resp.Map [ (Resp.Bulk_string "k", Resp.Bulk_string "v"); (Resp.Bulk_string "n", Resp.Null) ];
    ]
  in
  List.iter (fun value -> assert (decode (Resp_writer.to_string value) = value)) samples;

  let request = Resp.Array [ Resp.Bulk_string "LPUSH"; Resp.Bulk_string "queue"; Resp.Bulk_string "x" ] in
  let message = Resp_writer.to_string request in
  let reader = Resp_reader.create () in
  String.iteri
    (fun index character ->
      Resp_reader.feed reader (String.make 1 character);
      if index < String.length message - 1 then assert (ok (Resp_reader.next reader) = None))
    message;
  assert (ok (Resp_reader.next reader) = Some request);
  assert (ok (Resp_reader.next reader) = None);

  let reader = Resp_reader.create () in
  Resp_reader.feed reader "+A\r\n:7\r\n";
  assert (ok (Resp_reader.next reader) = Some (Resp.Simple_string "A"));
  assert (ok (Resp_reader.next reader) = Some (Resp.Integer 7L));
  assert (ok (Resp_reader.next reader) = None);

  let reader = Resp_reader.create () in
  Resp_reader.feed reader "+first\r\n$3\r\nab";
  assert (ok (Resp_reader.next reader) = Some (Resp.Simple_string "first"));
  assert (ok (Resp_reader.next reader) = None);
  Resp_reader.feed reader "c\r\n";
  assert (ok (Resp_reader.next reader) = Some (Resp.Bulk_string "abc"));
  assert (ok (Resp_reader.next reader) = None);

  let large = Resp.Bulk_string (String.make 5000 'z') in
  let message = Resp_writer.to_string large in
  let reader = Resp_reader.create () in
  let rec pump offset =
    if offset < String.length message then begin
      Resp_reader.feed reader (String.sub message offset (min 100 (String.length message - offset)));
      assert (ok (Resp_reader.next reader) = if offset + 100 >= String.length message then Some large else None);
      pump (offset + 100)
    end
  in
  pump 0;

  assert (failing "?1\r\n" = Resp_reader.Invalid_type_byte '?');
  assert (failing "$-1\r\n" = Resp_reader.Invalid_length);
  assert (failing "*-1\r\n" = Resp_reader.Invalid_length);
  assert (failing "$abc\r\n" = Resp_reader.Invalid_length);
  assert (failing "$007\r\n" = Resp_reader.Invalid_length);
  assert (failing ":12x\r\n" = Resp_reader.Invalid_integer);
  assert (failing ":\r\n" = Resp_reader.Invalid_integer);
  assert (failing "$99\r\n" = Resp_reader.Too_large);
  assert (failing "*99\r\n" = Resp_reader.Too_large);
  assert (failing ("+" ^ String.make 40 'a') = Resp_reader.Too_large);
  assert (failing (String.concat "" (List.init 40 (fun _ -> "*1\r\n"))) = Resp_reader.Too_large);
  assert (failing "$1\r\nabc\r\n" = Resp_reader.Missing_terminator);
  assert (failing "_x\r\n" = Resp_reader.Missing_terminator);

  assert (Resp_writer.to_string Reply.ok = "+OK\r\n");
  assert (Resp_writer.to_string Reply.pong = "+PONG\r\n");
  assert (Resp_writer.to_string Reply.null = "_\r\n");
  assert (Resp_writer.to_string (Reply.integer 3) = ":3\r\n");
  assert (Resp_writer.to_string (Reply.bulk "v") = "$1\r\nv\r\n");
  assert (Resp_writer.to_string (Reply.bulk_array [ "a"; "b" ]) = "*2\r\n$1\r\na\r\n$1\r\nb\r\n");
  assert (Resp_writer.to_string (Reply.array [ Reply.bulk "a"; Reply.integer 1 ]) = "*2\r\n$1\r\na\r\n:1\r\n");
  assert (Resp_writer.to_string (Reply.optional_bulk_array [ Some "a"; None; Some "" ]) = "*3\r\n$1\r\na\r\n_\r\n$0\r\n\r\n");
  assert (Resp_writer.to_string (Reply.optional_bulk_array []) = "*0\r\n");
  assert (Resp_writer.to_string (Reply.error "ERR nope") = "-ERR nope\r\n");
  assert (decode (Resp_writer.to_string Reply.hello) = Reply.hello)
