type t = { name : string; arguments : string list }

let max_bulk_length = 64 * 1024 * 1024

let add_header_line buffer marker count =
  Buffer.add_char buffer marker;
  Buffer.add_string buffer (string_of_int count);
  Buffer.add_string buffer "\r\n"

let add_bulk_string buffer word =
  add_header_line buffer '$' (String.length word);
  Buffer.add_string buffer word;
  Buffer.add_string buffer "\r\n"

let encode buffer words =
  add_header_line buffer '*' (List.length words);
  List.iter (add_bulk_string buffer) words
