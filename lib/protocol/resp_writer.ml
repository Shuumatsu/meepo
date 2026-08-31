module Make (Out : Byte_sink.S) = struct
  let terminator = "\r\n"
  let is_line_break character = match character with '\r' | '\n' -> true | _ -> false

  let single_line text =
    if String.exists is_line_break text then
      String.map (fun character -> if is_line_break character then ' ' else character) text
    else text

  let add_header out prefix header =
    Out.char out prefix;
    Out.string out header;
    Out.string out terminator

  let rec write out value =
    match value with
    | Resp.Simple_string text -> add_header out '+' (single_line text)
    | Resp.Simple_error text -> add_header out '-' (single_line text)
    | Resp.Integer number -> add_header out ':' (Int64.to_string number)
    | Resp.Bulk_string content ->
        add_header out '$' (string_of_int (String.length content));
        Out.string out content;
        Out.string out terminator
    | Resp.Array elements ->
        add_header out '*' (string_of_int (List.length elements));
        List.iter (write out) elements
    | Resp.Null ->
        Out.char out '_';
        Out.string out terminator
    | Resp.Map entries ->
        add_header out '%' (string_of_int (List.length entries));
        List.iter
          (fun (key, entry) ->
            write out key;
            write out entry)
          entries
end

module Buffer_out = struct
  type t = Buffer.t

  let char = Buffer.add_char
  let string = Buffer.add_string
end

module To_buffer = Make (Buffer_out)

let to_buffer = To_buffer.write

let to_string value =
  let buffer = Buffer.create 64 in
  to_buffer buffer value;
  Buffer.contents buffer
