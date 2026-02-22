open Meepo_core.Redis
module Assembler = Wire.Assembler
module Assembly_error = Wire.Assembly_error
module Protocol_error = Wire.Protocol_error
module Response = Wire.Response

let roomy = Wire.Request.max_bulk_length + 1024

let encoded requests =
  let wire = Buffer.create 64 in
  List.iter (Wire.Request.encode wire) requests;
  Buffer.contents wire

let ping = encoded [ [ "PING" ] ]
let words (frame : Wire.Request.t) = frame.name :: frame.arguments
let repeated count text = String.concat "" (List.init count (fun _ -> text))

let chunked ~size text =
  List.init
    ((String.length text + size - 1) / size)
    (fun index -> String.sub text (index * size) (min size (String.length text - (index * size))))

let assembly_error =
  Alcotest.testable (fun formatter error -> Format.pp_print_string formatter (Assembly_error.message error)) ( = )

let frames = Alcotest.(list (list string))
let assembled = Alcotest.result frames assembly_error

let drain assembler =
  let rec collect collected =
    match Assembler.next assembler with
    | Error error -> Error error
    | Ok None -> Ok (List.rev collected)
    | Ok (Some frame) -> collect (words frame :: collected)
  in
  collect []

let feed_all assembler chunk = Result.bind (Assembler.stash assembler chunk) (fun () -> drain assembler)

let assemble ?(limit = roomy) chunks =
  let assembler = Assembler.create ~unprocessed_limit:limit in
  List.fold_left
    (fun collected chunk -> Result.bind collected (fun before -> Result.map (List.append before) (feed_all assembler chunk)))
    (Ok []) chunks

let names assembler chunk = Result.map (List.map List.hd) (feed_all assembler chunk)

let feed_taking_first assembler chunk =
  Result.bind (Assembler.stash assembler chunk) (fun () ->
      Result.map (Option.map (fun (frame : Wire.Request.t) -> frame.name)) (Assembler.next assembler))

let check_at_frame_boundary assembler =
  Alcotest.(check (result (list string) assembly_error)) "no dangling bytes" (Ok [ "PING" ]) (names assembler ping)

let every_split_point_yields_the_same_frames () =
  let wire = encoded [ [ "SET"; "key"; "value" ]; [ "GET"; "key" ] ] in
  let expected = Ok [ [ "SET"; "key"; "value" ]; [ "GET"; "key" ] ] in
  Alcotest.check assembled "whole" expected (assemble [ wire ]);
  for split_at = 0 to String.length wire do
    let head = String.sub wire 0 split_at and tail = String.sub wire split_at (String.length wire - split_at) in
    Alcotest.check assembled (Printf.sprintf "split at byte %d" split_at) expected (assemble [ head; tail ])
  done

let a_taken_frame_leaves_the_rest_for_later () =
  let wire = encoded [ [ "PING" ]; [ "GET"; "a" ]; [ "GET"; "b" ] ] in
  let assembler = Assembler.create ~unprocessed_limit:roomy in
  Alcotest.(check bool) "the first frame comes back alone" true (feed_taking_first assembler wire = Ok (Some "PING"));
  Alcotest.(check (result (list string) assembly_error)) "the rest follows" (Ok [ "GET"; "GET" ]) (names assembler "");
  check_at_frame_boundary assembler

let stashed_bytes_wait_behind_the_taken_frame () =
  let wire = encoded [ [ "BLPOP"; "list"; "0" ]; [ "GET"; "a" ] ] in
  let cut = String.length wire - 3 in
  let assembler = Assembler.create ~unprocessed_limit:roomy in
  Alcotest.(check bool) "the first frame is taken" true (feed_taking_first assembler (String.sub wire 0 cut) = Ok (Some "BLPOP"));
  Alcotest.(check (result unit assembly_error))
    "the truncated tail is stored" (Ok ())
    (Assembler.stash assembler (String.sub wire cut 3));
  Alcotest.(check (result unit assembly_error)) "a later arrival is stored" (Ok ()) (Assembler.stash assembler ping);
  Alcotest.(check (result (list string) assembly_error))
    "stored frames follow in order"
    (Ok [ "GET"; "PING" ])
    (names assembler "");
  check_at_frame_boundary assembler

let stashing_counts_against_the_limit () =
  let assembler = Assembler.create ~unprocessed_limit:64 in
  Alcotest.(check (result unit assembly_error)) "up to the limit" (Ok ()) (Assembler.stash assembler (String.make 64 'x'));
  Alcotest.(check (result unit assembly_error))
    "one byte beyond" (Error Assembly_error.Input_limit_exceeded) (Assembler.stash assembler "x")

let processed_bytes_do_not_accumulate () =
  let frame = encoded [ [ "SET"; "key"; "value" ] ] in
  let assembler = Assembler.create ~unprocessed_limit:(2 * String.length frame) in
  let handled =
    List.fold_left
      (fun handled chunk -> handled + List.length (Result.get_ok (feed_all assembler chunk)))
      0
      (chunked ~size:7 (repeated 1000 frame))
  in
  Alcotest.(check int) "every frame" 1000 handled

let a_frame_beyond_the_limit_is_rejected () =
  let wire = encoded [ [ "SET"; "k"; String.make 100 'x' ] ] in
  Alcotest.check assembled "limit" (Error Assembly_error.Input_limit_exceeded) (assemble ~limit:64 (chunked ~size:16 wire))

let count_frames assembler arrived =
  match feed_all assembler arrived with
  | Ok frames -> List.length frames
  | Error error -> Alcotest.fail (Assembly_error.message error)

let a_pipeline_spanning_many_arrivals_yields_every_frame () =
  let count = 1 lsl 16 in
  let assembler = Assembler.create ~unprocessed_limit:(1 lsl 20) in
  let handled =
    List.fold_left
      (fun handled chunk -> handled + count_frames assembler chunk)
      0
      (chunked ~size:(16 * 1024) (repeated count ping))
  in
  Alcotest.(check int) "every frame" count handled

let a_stashed_backlog_yields_every_frame () =
  let count = 1 lsl 16 in
  let assembler = Assembler.create ~unprocessed_limit:(1 lsl 20) in
  List.iter (fun chunk -> Result.get_ok (Assembler.stash assembler chunk)) (chunked ~size:(16 * 1024) (repeated count ping));
  Alcotest.(check int) "every frame" count (count_frames assembler "")

let input_sliding_near_the_limit_stays_within_it () =
  let limit = 64 * 1024 in
  let assembler = Assembler.create ~unprocessed_limit:limit in
  Result.get_ok (Assembler.stash assembler (repeated ((limit - String.length ping) / String.length ping) ping));
  for _ = 1 to 10_000 do
    Alcotest.(check bool) "one frame out, one frame in" true (feed_taking_first assembler ping = Ok (Some "PING"))
  done

let a_large_value_arriving_in_small_pieces_is_assembled_once () =
  let value = String.init (4 * 1024 * 1024) (fun index -> Char.chr (index land 0xff)) in
  let wire = encoded [ [ "SET"; "key"; value ] ] in
  Alcotest.check assembled "one frame" (Ok [ [ "SET"; "key"; value ] ]) (assemble (chunked ~size:4096 wire))

let a_frame_of_a_million_arguments_is_assembled_from_small_pieces () =
  let count = 1024 * 1024 in
  let arguments = List.init count (fun index -> string_of_int (index land 7)) in
  match assemble (chunked ~size:1021 (encoded [ arguments ])) with
  | Ok [ frame ] -> Alcotest.(check bool) "every argument in order" true (frame = arguments)
  | Ok _ | Error _ -> Alcotest.fail "expected exactly one frame"

let protocol_error input =
  match assemble [ input ] with Error (Assembly_error.Protocol error) -> Some error | Ok _ | Error _ -> None

let check_protocol_error label expected input =
  Alcotest.(check (option string))
    label
    (Some (Protocol_error.message expected))
    (Option.map Protocol_error.message (protocol_error input));
  Alcotest.(check bool) (label ^ " (variant)") true (protocol_error input = Some expected)

let malformed_headers_are_rejected () =
  check_protocol_error "not a bulk" (Expected_bulk_header { found = '+' }) "*1\r\n+OK\r\n";
  check_protocol_error "not an array" (Expected_array_header { found = 'P' }) "PING\r\n";
  check_protocol_error "array count" Invalid_multibulk_length "*x\r\n";
  check_protocol_error "bulk length" Invalid_bulk_length "*1\r\n$x\r\n";
  check_protocol_error "null bulk" Invalid_bulk_length "*1\r\n$-1\r\n";
  check_protocol_error "line feed" (Expected_line_feed { found = 'X' }) "*1\rX";
  check_protocol_error "empty line" Empty_header_line "\r\n";
  check_protocol_error "bulk terminator" Missing_crlf_after_bulk "*1\r\n$4\r\nPINGXX";
  check_protocol_error "plus sign" Invalid_multibulk_length "*+1\r\n";
  check_protocol_error "space" Invalid_bulk_length "*1\r\n$ 4\r\n";
  check_protocol_error "bare minus" Invalid_multibulk_length "*-\r\n";
  check_protocol_error "overflow" Invalid_multibulk_length "*9223372036854775808\r\n"

let counts_and_lengths_beyond_limits_are_rejected () =
  check_protocol_error "argument count" Invalid_multibulk_length (Printf.sprintf "*%d\r\n" ((1024 * 1024) + 1));
  check_protocol_error "bulk length" Invalid_bulk_length (Printf.sprintf "*1\r\n$%d\r\n" (Wire.Request.max_bulk_length + 1))

let a_header_line_is_rejected_once_it_reaches_the_length_limit () =
  Alcotest.check assembled "one byte short still waits" (Ok []) (assemble [ String.make 31 '*' ]);
  check_protocol_error "array header" Multibulk_count_too_long (String.make 32 '*');
  check_protocol_error "garbage" Multibulk_count_too_long (String.make 128 '*');
  check_protocol_error "bulk header" Bulk_count_too_long ("*1\r\n" ^ String.make 32 '$')

let empty_and_null_arrays_are_consumed_without_a_frame () =
  Alcotest.check assembled "skipped" (Ok [ [ "PING" ] ]) (assemble [ "*0\r\n*-1\r\n" ^ ping ]);
  Alcotest.check assembled "largest negative" (Ok [ [ "PING" ] ]) (assemble [ "*-9223372036854775807\r\n" ^ ping ])

let leading_zeros_are_valid () = Alcotest.check assembled "frame" (Ok [ [ "PING" ] ]) (assemble [ "*01\r\n$004\r\nPING\r\n" ])

let unexpected_bytes_render_as_printable_ascii () =
  let message error = Protocol_error.message error in
  Alcotest.(check string)
    "carriage return" {|Protocol error: expected '*', got '\r'|}
    (message (Expected_array_header { found = '\r' }));
  Alcotest.(check string)
    "high byte" {|Protocol error: expected '$', got '\xff'|}
    (message (Expected_bulk_header { found = '\xff' }));
  Alcotest.(check string)
    "letter" {|Protocol error: expected '\n' after '\r', got 'X'|}
    (message (Expected_line_feed { found = 'X' }));
  Alcotest.(check string) "quotes and controls" {|a\"b\'c\\d\te\x00|} (Wire.Error_reply.escape "a\"b'c\\d\te\x00")

let an_assembly_error_becomes_an_err_reply () =
  Alcotest.(check (pair string string))
    "protocol"
    ("ERR", "Protocol error: invalid bulk length")
    (let reply = Assembly_error.reply (Protocol Invalid_bulk_length) in
     (reply.code, reply.message));
  Alcotest.(check string) "limit" "request exceeds the input buffer limit" (Assembly_error.message Input_limit_exceeded)

let a_request_encodes_as_an_array_of_bulk_strings () =
  Alcotest.(check string)
    "appended" "*1\r\n$4\r\nPING\r\n*3\r\n$3\r\nSET\r\n$3\r\nkey\r\n$0\r\n\r\n"
    (encoded [ [ "PING" ]; [ "SET"; "key"; "" ] ])

let response value =
  let wire = Buffer.create 32 in
  Response.encode wire value;
  Buffer.contents wire

let every_value_kind_encodes_as_resp3 () =
  let check label expected value = Alcotest.(check string) label expected (response value) in
  check "simple string" "+OK\r\n" (Simple_string "OK");
  check "simple error" "-ERR boom\r\n" (Simple_error { code = "ERR"; message = "boom" });
  check "integer" ":42\r\n" (Integer 42);
  check "negative integer" ":-7\r\n" (Integer (-7));
  check "bulk string" "$5\r\nhello\r\n" (Bulk_string "hello");
  check "empty bulk string" "$0\r\n\r\n" (Bulk_string "");
  check "binary bulk string" "$4\r\n\r\n\x00\xff\r\n" (Bulk_string "\r\n\x00\xff");
  check "null" "_\r\n" Null;
  check "empty array" "*0\r\n" (Array []);
  check "array" "*3\r\n$1\r\na\r\n_\r\n:1\r\n" (Array [ Bulk_string "a"; Null; Integer 1 ]);
  check "map" "%2\r\n$6\r\nserver\r\n$5\r\nmeepo\r\n$5\r\nproto\r\n:3\r\n"
    (Map [ (Bulk_string "server", Bulk_string "meepo"); (Bulk_string "proto", Integer 3) ]);
  check "nested" "*2\r\n*2\r\n+OK\r\n-ERR no\r\n%1\r\n:1\r\n*0\r\n"
    (Array [ Array [ Simple_string "OK"; Simple_error { code = "ERR"; message = "no" } ]; Map [ (Integer 1, Array []) ] ])

let a_line_break_in_a_line_value_is_refused () =
  let refused value = match response value with _ -> false | exception Invalid_argument _ -> true in
  Alcotest.(check bool) "simple string" true (refused (Simple_string "a\r\nb"));
  Alcotest.(check bool) "error message" true (refused (Simple_error { code = "ERR"; message = "a\nb" }))

let command_generator = QCheck2.Gen.(list_size (int_range 1 5) (string_size (int_range 0 63)))

let assemble_in_chunks wire chunk_sizes =
  let assembler = Assembler.create ~unprocessed_limit:roomy in
  let sizes = Array.of_list chunk_sizes in
  let rec feed collected offset turn =
    if offset >= String.length wire then Ok collected
    else
      let size = min sizes.(turn mod Array.length sizes) (String.length wire - offset) in
      Result.bind
        (feed_all assembler (String.sub wire offset size))
        (fun fed -> feed (collected @ fed) (offset + size) (turn + 1))
  in
  feed [] 0 0

let chunking_does_not_affect_the_frame_sequence =
  QCheck2.Test.make ~name:"chunking does not affect the frame sequence" ~count:300
    QCheck2.Gen.(pair (list_size (int_range 1 7) command_generator) (list_size (int_range 1 7) (int_range 1 63)))
    (fun (commands, chunk_sizes) ->
      let wire = encoded commands in
      assemble_in_chunks wire chunk_sizes = Ok commands && assemble_in_chunks wire [ String.length wire ] = Ok commands)

let arbitrary_bytes_never_raise =
  QCheck2.Test.make ~name:"arbitrary bytes never raise" ~count:500
    QCheck2.Gen.(pair (string_size (int_range 0 511)) (list_size (int_range 1 4) (int_range 1 31)))
    (fun (noise, chunk_sizes) ->
      ignore (assemble_in_chunks noise chunk_sizes);
      true)

let corrupted_frames_never_raise =
  QCheck2.Test.make ~name:"corrupted frames never raise" ~count:500
    QCheck2.Gen.(triple command_generator nat char)
    (fun (command, position, byte) ->
      let wire = Bytes.of_string (encoded [ command ]) in
      Bytes.set wire (position mod Bytes.length wire) byte;
      ignore (assemble_in_chunks (Bytes.to_string wire) [ 1; 3; 7 ]);
      true)

let () =
  Alcotest.run "wire"
    [
      ( "framing",
        [
          Alcotest.test_case "every split point yields the same frames" `Quick every_split_point_yields_the_same_frames;
          Alcotest.test_case "a taken frame leaves the rest for later" `Quick a_taken_frame_leaves_the_rest_for_later;
          Alcotest.test_case "stashed bytes wait behind the taken frame" `Quick stashed_bytes_wait_behind_the_taken_frame;
          Alcotest.test_case "stashing counts against the limit" `Quick stashing_counts_against_the_limit;
          Alcotest.test_case "processed bytes do not accumulate" `Quick processed_bytes_do_not_accumulate;
          Alcotest.test_case "a frame beyond the limit is rejected" `Quick a_frame_beyond_the_limit_is_rejected;
          Alcotest.test_case "a pipeline spanning many arrivals yields every frame" `Quick
            a_pipeline_spanning_many_arrivals_yields_every_frame;
          Alcotest.test_case "a stashed backlog yields every frame" `Quick a_stashed_backlog_yields_every_frame;
          Alcotest.test_case "input sliding near the limit stays within it" `Quick input_sliding_near_the_limit_stays_within_it;
          Alcotest.test_case "a large value arriving in small pieces is assembled once" `Quick
            a_large_value_arriving_in_small_pieces_is_assembled_once;
          Alcotest.test_case "a frame of a million arguments is assembled from small pieces" `Quick
            a_frame_of_a_million_arguments_is_assembled_from_small_pieces;
          Alcotest.test_case "empty and null arrays are consumed without a frame" `Quick
            empty_and_null_arrays_are_consumed_without_a_frame;
          Alcotest.test_case "leading zeros are valid" `Quick leading_zeros_are_valid;
          Alcotest.test_case "a request encodes as an array of bulk strings" `Quick
            a_request_encodes_as_an_array_of_bulk_strings;
        ] );
      ( "protocol errors",
        [
          Alcotest.test_case "malformed headers are rejected" `Quick malformed_headers_are_rejected;
          Alcotest.test_case "counts and lengths beyond limits are rejected" `Quick
            counts_and_lengths_beyond_limits_are_rejected;
          Alcotest.test_case "a header line is rejected once it reaches the length limit" `Quick
            a_header_line_is_rejected_once_it_reaches_the_length_limit;
          Alcotest.test_case "unexpected bytes render as printable ascii" `Quick unexpected_bytes_render_as_printable_ascii;
          Alcotest.test_case "an assembly error becomes an ERR reply" `Quick an_assembly_error_becomes_an_err_reply;
        ] );
      ( "responses",
        [
          Alcotest.test_case "every value kind encodes as RESP3" `Quick every_value_kind_encodes_as_resp3;
          Alcotest.test_case "a line break in a line value is refused" `Quick a_line_break_in_a_line_value_is_refused;
        ] );
      ( "properties",
        List.map QCheck_alcotest.to_alcotest
          [ chunking_does_not_affect_the_frame_sequence; arbitrary_bytes_never_raise; corrupted_frames_never_raise ] );
    ]
