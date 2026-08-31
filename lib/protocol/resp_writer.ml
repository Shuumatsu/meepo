let terminator = "\r\n"
let is_line_break character = match character with '\r' | '\n' -> true | _ -> false

let single_line text =
  if String.exists is_line_break text then String.map (fun character -> if is_line_break character then ' ' else character) text
  else text

let add_header buffer prefix header =
  Buffer.add_char buffer prefix;
  Buffer.add_string buffer header;
  Buffer.add_string buffer terminator

let rec to_buffer buffer value =
  match value with
  | Resp.Simple_string text -> add_header buffer '+' (single_line text)
  | Resp.Simple_error text -> add_header buffer '-' (single_line text)
  | Resp.Integer number -> add_header buffer ':' (Int64.to_string number)
  | Resp.Bulk_string content ->
      add_header buffer '$' (string_of_int (String.length content));
      Buffer.add_string buffer content;
      Buffer.add_string buffer terminator
  | Resp.Array elements ->
      add_header buffer '*' (string_of_int (List.length elements));
      List.iter (to_buffer buffer) elements
  | Resp.Null -> Buffer.add_string buffer ("_" ^ terminator)
  | Resp.Map entries ->
      add_header buffer '%' (string_of_int (List.length entries));
      List.iter
        (fun (key, entry) ->
          to_buffer buffer key;
          to_buffer buffer entry)
        entries

let to_string value =
  let buffer = Buffer.create 64 in
  to_buffer buffer value;
  Buffer.contents buffer
