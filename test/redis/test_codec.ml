module Reply = Meepo_redis.Reply
module Frame = Meepo_redis.Frame
module Reader = Meepo_redis.Reader

let ok = function Ok value -> value | Error _ -> failwith "expected Ok"

let decode text =
  let reader = Reader.create () in
  Reader.feed reader text;
  match ok (Reader.next reader) with Some value -> value | None -> failwith "expected a complete value"

let failing text =
  let reader = Reader.create ~max_bulk_length:16 ~max_elements:4 () in
  Reader.feed reader text;
  match Reader.next reader with Error error -> error | Ok _ -> failwith "expected Error"

let () =
  assert (Frame_text.to_string (Frame.Simple_string "OK") = "+OK\r\n");
  assert (Frame_text.to_string (Frame.Simple_error "ERR bad") = "-ERR bad\r\n");
  assert (Frame_text.to_string (Frame.Integer 42L) = ":42\r\n");
  assert (Frame_text.to_string (Frame.Integer (-1L)) = ":-1\r\n");
  assert (Frame_text.to_string (Frame.Bulk_string "hello") = "$5\r\nhello\r\n");
  assert (Frame_text.to_string (Frame.Bulk_string "") = "$0\r\n\r\n");
  assert (Frame_text.to_string (Frame.Bulk_string "a\000b") = "$3\r\na\000b\r\n");
  assert (Frame_text.to_string Frame.Null = "_\r\n");
  assert (Frame_text.to_string (Frame.Array []) = "*0\r\n");
  assert (Frame_text.to_string (Frame.Array [ Frame.Integer 1L; Frame.Array [ Frame.Null ] ]) = "*2\r\n:1\r\n*1\r\n_\r\n");
  assert (Frame_text.to_string (Frame.Map [ (Frame.Bulk_string "proto", Frame.Integer 3L) ]) = "%1\r\n$5\r\nproto\r\n:3\r\n");
  assert (Frame_text.to_string (Frame.Simple_error "ERR bad\r\n+OK") = "-ERR bad  +OK\r\n");

  let samples =
    [
      Frame.Simple_string "OK";
      Frame.Simple_error "ERR bad";
      Frame.Integer 0L;
      Frame.Integer Int64.min_int;
      Frame.Integer Int64.max_int;
      Frame.Bulk_string "";
      Frame.Bulk_string "a\000b";
      Frame.Null;
      Frame.Array [];
      Frame.Array [ Frame.Bulk_string "x"; Frame.Null; Frame.Array [ Frame.Integer 7L ] ];
      Frame.Map [ (Frame.Bulk_string "k", Frame.Bulk_string "v"); (Frame.Bulk_string "n", Frame.Null) ];
    ]
  in
  List.iter (fun value -> assert (decode (Frame_text.to_string value) = value)) samples;

  let request = Frame.Array [ Frame.Bulk_string "LPUSH"; Frame.Bulk_string "queue"; Frame.Bulk_string "x" ] in
  let message = Frame_text.to_string request in
  let reader = Reader.create () in
  String.iteri
    (fun index character ->
      Reader.feed reader (String.make 1 character);
      if index < String.length message - 1 then assert (ok (Reader.next reader) = None))
    message;
  assert (ok (Reader.next reader) = Some request);
  assert (ok (Reader.next reader) = None);

  let reader = Reader.create () in
  Reader.feed reader "+A\r\n:7\r\n";
  assert (ok (Reader.next reader) = Some (Frame.Simple_string "A"));
  assert (ok (Reader.next reader) = Some (Frame.Integer 7L));
  assert (ok (Reader.next reader) = None);

  let reader = Reader.create () in
  Reader.feed reader "+first\r\n$3\r\nab";
  assert (ok (Reader.next reader) = Some (Frame.Simple_string "first"));
  assert (ok (Reader.next reader) = None);
  Reader.feed reader "c\r\n";
  assert (ok (Reader.next reader) = Some (Frame.Bulk_string "abc"));
  assert (ok (Reader.next reader) = None);

  let large = Frame.Bulk_string (String.make 5000 'z') in
  let message = Frame_text.to_string large in
  let reader = Reader.create () in
  let rec pump offset =
    if offset < String.length message then begin
      Reader.feed reader (String.sub message offset (min 100 (String.length message - offset)));
      assert (ok (Reader.next reader) = if offset + 100 >= String.length message then Some large else None);
      pump (offset + 100)
    end
  in
  pump 0;

  assert (failing "?1\r\n" = Reader.Invalid_type_byte '?');
  assert (failing "$-1\r\n" = Reader.Invalid_length);
  assert (failing "*-1\r\n" = Reader.Invalid_length);
  assert (failing "$abc\r\n" = Reader.Invalid_length);
  assert (failing "$007\r\n" = Reader.Invalid_length);
  assert (failing ":12x\r\n" = Reader.Invalid_integer);
  assert (failing ":\r\n" = Reader.Invalid_integer);
  assert (failing "$99\r\n" = Reader.Too_large);
  assert (failing "*99\r\n" = Reader.Too_large);
  assert (failing ("+" ^ String.make 40 'a') = Reader.Too_large);
  assert (failing (String.concat "" (List.init 40 (fun _ -> "*1\r\n"))) = Reader.Too_large);
  assert (failing "$1\r\nabc\r\n" = Reader.Missing_terminator);
  assert (failing "_x\r\n" = Reader.Missing_terminator);

  assert (Frame_text.to_string Reply.ok = "+OK\r\n");
  assert (Frame_text.to_string Reply.pong = "+PONG\r\n");
  assert (Frame_text.to_string Reply.null = "_\r\n");
  assert (Frame_text.to_string (Reply.integer 3) = ":3\r\n");
  assert (Frame_text.to_string (Reply.bulk "v") = "$1\r\nv\r\n");
  assert (Frame_text.to_string (Reply.bulk_array [ "a"; "b" ]) = "*2\r\n$1\r\na\r\n$1\r\nb\r\n");
  assert (Frame_text.to_string (Reply.array [ Reply.bulk "a"; Reply.integer 1 ]) = "*2\r\n$1\r\na\r\n:1\r\n");
  assert (Frame_text.to_string (Reply.optional_bulk_array [ Some "a"; None; Some "" ]) = "*3\r\n$1\r\na\r\n_\r\n$0\r\n\r\n");
  assert (Frame_text.to_string (Reply.optional_bulk_array []) = "*0\r\n");
  assert (Frame_text.to_string (Reply.error "ERR nope") = "-ERR nope\r\n");
  assert (decode (Frame_text.to_string Reply.hello) = Reply.hello)
