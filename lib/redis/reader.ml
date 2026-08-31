type error = Invalid_type_byte of char | Invalid_length | Invalid_integer | Missing_terminator | Too_large
type t = { mutable buffer : Bytes.t; mutable start : int; mutable stop : int; max_bulk_length : int; max_elements : int }

let default_max_bulk_length = 512 * 1024 * 1024
let default_max_elements = 1024 * 1024
let maximum_depth = 32
let initial_capacity = 1024

let create ?(max_bulk_length = default_max_bulk_length) ?(max_elements = default_max_elements) () =
  { buffer = Bytes.create initial_capacity; start = 0; stop = 0; max_bulk_length; max_elements }

let ensure_room reader required =
  if reader.stop + required > Bytes.length reader.buffer then begin
    let pending = reader.stop - reader.start in
    if reader.start > 0 then begin
      Bytes.blit reader.buffer reader.start reader.buffer 0 pending;
      reader.start <- 0;
      reader.stop <- pending
    end;
    if pending + required > Bytes.length reader.buffer then begin
      let capacity = ref (Bytes.length reader.buffer) in
      while !capacity < pending + required do
        capacity := !capacity * 2
      done;
      let grown = Bytes.create !capacity in
      Bytes.blit reader.buffer 0 grown 0 pending;
      reader.buffer <- grown
    end
  end

let append reader length blit =
  if length > 0 then begin
    ensure_room reader length;
    blit reader.buffer reader.stop;
    reader.stop <- reader.stop + length
  end

let feed reader chunk =
  let length = String.length chunk in
  append reader length (fun buffer position -> Bytes.blit_string chunk 0 buffer position length)

let feed_cstruct reader chunk =
  let length = Cstruct.length chunk in
  append reader length (fun buffer position -> Cstruct.blit_to_bytes chunk 0 buffer position length)

type step = Complete of Frame.t * int | Incomplete | Invalid of error

let find_terminator reader ~pos =
  let rec search index =
    if index + 1 >= reader.stop then None
    else if Bytes.get reader.buffer index = '\r' && Bytes.get reader.buffer (index + 1) = '\n' then Some index
    else search (index + 1)
  in
  search pos

let line reader ~pos ~stop = Bytes.sub_string reader.buffer pos (stop - pos)

let with_line reader ~pos ~continue =
  match find_terminator reader ~pos with
  | None -> if reader.stop - pos > reader.max_bulk_length then Invalid Too_large else Incomplete
  | Some stop -> continue ~stop

let with_count reader ~pos ~limit ~continue =
  with_line reader ~pos ~continue:(fun ~stop ->
      match Integer.of_string (line reader ~pos ~stop) with
      | None -> Invalid Invalid_length
      | Some number ->
          if Int64.compare number 0L < 0 then Invalid Invalid_length
          else if Int64.compare number (Int64.of_int limit) > 0 then Invalid Too_large
          else continue ~pos:(stop + 2) ~count:(Int64.to_int number))

let parse_text reader ~pos ~wrap =
  with_line reader ~pos ~continue:(fun ~stop -> Complete (wrap (line reader ~pos ~stop), stop + 2))

let parse_number reader ~pos =
  with_line reader ~pos ~continue:(fun ~stop ->
      match Integer.of_string (line reader ~pos ~stop) with
      | None -> Invalid Invalid_integer
      | Some number -> Complete (Frame.Integer number, stop + 2))

let parse_null reader ~pos =
  with_line reader ~pos ~continue:(fun ~stop ->
      if stop = pos then Complete (Frame.Null, stop + 2) else Invalid Missing_terminator)

let parse_bulk reader ~pos =
  with_count reader ~pos ~limit:reader.max_bulk_length ~continue:(fun ~pos ~count ->
      if pos + count + 2 > reader.stop then Incomplete
      else if Bytes.get reader.buffer (pos + count) <> '\r' || Bytes.get reader.buffer (pos + count + 1) <> '\n' then
        Invalid Missing_terminator
      else Complete (Frame.Bulk_string (Bytes.sub_string reader.buffer pos count), pos + count + 2))

let rec parse reader ~pos ~depth =
  if depth > maximum_depth then Invalid Too_large
  else if pos >= reader.stop then Incomplete
  else
    match Bytes.get reader.buffer pos with
    | '+' -> parse_text reader ~pos:(pos + 1) ~wrap:(fun text -> Frame.Simple_string text)
    | '-' -> parse_text reader ~pos:(pos + 1) ~wrap:(fun text -> Frame.Simple_error text)
    | ':' -> parse_number reader ~pos:(pos + 1)
    | '_' -> parse_null reader ~pos:(pos + 1)
    | '$' -> parse_bulk reader ~pos:(pos + 1)
    | '*' -> parse_array reader ~pos:(pos + 1) ~depth
    | '%' -> parse_map reader ~pos:(pos + 1) ~depth
    | prefix -> Invalid (Invalid_type_byte prefix)

and parse_array reader ~pos ~depth =
  with_count reader ~pos ~limit:reader.max_elements ~continue:(fun ~pos ~count ->
      parse_elements reader ~pos ~depth ~remaining:count ~collected:[])

and parse_elements reader ~pos ~depth ~remaining ~collected =
  if remaining = 0 then Complete (Frame.Array (List.rev collected), pos)
  else
    match parse reader ~pos ~depth:(depth + 1) with
    | Complete (element, next) ->
        parse_elements reader ~pos:next ~depth ~remaining:(remaining - 1) ~collected:(element :: collected)
    | (Incomplete | Invalid _) as step -> step

and parse_map reader ~pos ~depth =
  with_count reader ~pos ~limit:reader.max_elements ~continue:(fun ~pos ~count ->
      parse_entries reader ~pos ~depth ~remaining:count ~collected:[])

and parse_entries reader ~pos ~depth ~remaining ~collected =
  if remaining = 0 then Complete (Frame.Map (List.rev collected), pos)
  else
    match parse reader ~pos ~depth:(depth + 1) with
    | Complete (key, after_key) -> (
        match parse reader ~pos:after_key ~depth:(depth + 1) with
        | Complete (entry, after_entry) ->
            parse_entries reader ~pos:after_entry ~depth ~remaining:(remaining - 1) ~collected:((key, entry) :: collected)
        | (Incomplete | Invalid _) as step -> step)
    | (Incomplete | Invalid _) as step -> step

let next reader =
  match parse reader ~pos:reader.start ~depth:0 with
  | Complete (value, consumed) ->
      if consumed = reader.stop then begin
        reader.start <- 0;
        reader.stop <- 0
      end
      else reader.start <- consumed;
      Ok (Some value)
  | Incomplete -> Ok None
  | Invalid error -> Error error
