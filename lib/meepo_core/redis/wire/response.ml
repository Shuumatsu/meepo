type t =
  | Simple_string of string
  | Simple_error of Error_reply.t
  | Integer of int
  | Bulk_string of string
  | Null
  | Array of t list
  | Map of (t * t) list

let add_line buffer marker body =
  Buffer.add_char buffer marker;
  Buffer.add_string buffer body;
  Buffer.add_string buffer "\r\n"

let require_single_line text =
  if String.exists (fun byte -> byte = '\r' || byte = '\n') text then
    invalid_arg (Printf.sprintf "Response.encode: a line break in %S would desynchronise the reply stream" text)

let rec encode buffer = function
  | Simple_string text ->
      require_single_line text;
      add_line buffer '+' text
  | Simple_error { code; message } ->
      require_single_line code;
      require_single_line message;
      add_line buffer '-' (code ^ " " ^ message)
  | Integer value -> add_line buffer ':' (string_of_int value)
  | Bulk_string bytes ->
      add_line buffer '$' (string_of_int (String.length bytes));
      Buffer.add_string buffer bytes;
      Buffer.add_string buffer "\r\n"
  | Null -> add_line buffer '_' ""
  | Array elements ->
      add_line buffer '*' (string_of_int (List.length elements));
      List.iter (encode buffer) elements
  | Map pairs ->
      add_line buffer '%' (string_of_int (List.length pairs));
      List.iter
        (fun (key, value) ->
          encode buffer key;
          encode buffer value)
        pairs
