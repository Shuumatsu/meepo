module Make (Out : Meepo_byte_sink.S) = struct
  let terminator = "\r\n"
  let is_line_break character = match character with '\r' | '\n' -> true | _ -> false

  let single_line text =
    if String.exists is_line_break text then
      String.map (fun character -> if is_line_break character then ' ' else character) text
    else text

  let add_header out prefix header =
    Out.add_char out prefix;
    Out.add_string out header;
    Out.add_string out terminator

  let rec write out value =
    match value with
    | Frame.Simple_string text -> add_header out '+' (single_line text)
    | Frame.Simple_error text -> add_header out '-' (single_line text)
    | Frame.Integer number -> add_header out ':' (Int64.to_string number)
    | Frame.Bulk_string content ->
        add_header out '$' (string_of_int (String.length content));
        Out.add_string out content;
        Out.add_string out terminator
    | Frame.Array elements ->
        add_header out '*' (string_of_int (List.length elements));
        List.iter (write out) elements
    | Frame.Null ->
        Out.add_char out '_';
        Out.add_string out terminator
    | Frame.Map entries ->
        add_header out '%' (string_of_int (List.length entries));
        List.iter
          (fun (key, entry) ->
            write out key;
            write out entry)
          entries
end
