type stage =
  | Array_header
  | Bulk_header of { arguments_remaining : int }
  | Bulk_body of { arguments_remaining : int; bytes_remaining : int }

type argument = { offset : int; length : int }
type t = { stage : stage; scanned : int; arguments_latest_first : argument list }
type outcome = Complete of { frame : Request.t option; length : int } | Incomplete of t
type header_line = { content : string; stop : int }

let start = { stage = Array_header; scanned = 0; arguments_latest_first = [] }
let max_argument_count = 1024 * 1024
let max_header_line_length = 32
let crlf_length = 2
let ( let* ) = Result.bind

let read_header_line input ~from ~too_long =
  let available = Unprocessed.length input - from in
  let searchable = min available max_header_line_length in
  let rec carriage_return offset =
    if offset = searchable then None
    else if Unprocessed.get input (from + offset) = '\r' then Some offset
    else carriage_return (offset + 1)
  in
  match carriage_return 0 with
  | None -> if available >= max_header_line_length then Error too_long else Ok None
  | Some carriage_return ->
      let line_feed = carriage_return + 1 in
      if line_feed >= available then Ok None
      else
        begin match Unprocessed.get input (from + line_feed) with
        | '\n' ->
            Ok (Some { content = Unprocessed.sub input ~offset:from ~length:carriage_return; stop = from + line_feed + 1 })
        | found -> Error (Protocol_error.Expected_line_feed { found })
        end

let is_digit = function '0' .. '9' -> true | _ -> false

let decimal text =
  let negative = String.starts_with ~prefix:"-" text in
  let digits = if negative then String.sub text 1 (String.length text - 1) else text in
  if digits = "" || not (String.for_all is_digit digits) then None
  else Option.map (fun magnitude -> if negative then Int64.neg magnitude else magnitude) (Int64.of_string_opt digits)

let marked_decimal line ~marker ~missing_marker ~invalid =
  if line = "" then Error Protocol_error.Empty_header_line
  else if line.[0] <> marker then Error (missing_marker line.[0])
  else Option.to_result ~none:invalid (decimal (String.sub line 1 (String.length line - 1)))

let argument_count line =
  let* count =
    marked_decimal line ~marker:'*'
      ~missing_marker:(fun found -> Protocol_error.Expected_array_header { found })
      ~invalid:Protocol_error.Invalid_multibulk_length
  in
  if Int64.compare count 0L <= 0 then Ok 0
  else if Int64.compare count (Int64.of_int max_argument_count) > 0 then Error Protocol_error.Invalid_multibulk_length
  else Ok (Int64.to_int count)

let bulk_length line =
  let* length =
    marked_decimal line ~marker:'$'
      ~missing_marker:(fun found -> Protocol_error.Expected_bulk_header { found })
      ~invalid:Protocol_error.Invalid_bulk_length
  in
  if Int64.compare length 0L < 0 || Int64.compare length (Int64.of_int Request.max_bulk_length) > 0 then
    Error Protocol_error.Invalid_bulk_length
  else Ok (Int64.to_int length)

let complete t input =
  let words = List.rev_map (fun { offset; length } -> Unprocessed.sub input ~offset ~length) t.arguments_latest_first in
  let frame = match words with [] -> None | name :: arguments -> Some { Request.name; arguments } in
  Complete { frame; length = t.scanned }

let rec scan t input =
  match t.stage with
  | Array_header -> begin
      let* line = read_header_line input ~from:t.scanned ~too_long:Protocol_error.Multibulk_count_too_long in
      match line with
      | None -> Ok (Incomplete t)
      | Some { content; stop } ->
          let* arguments_remaining = argument_count content in
          if arguments_remaining = 0 then Ok (complete { t with scanned = stop } input)
          else scan { t with stage = Bulk_header { arguments_remaining }; scanned = stop } input
    end
  | Bulk_header { arguments_remaining } -> begin
      let* line = read_header_line input ~from:t.scanned ~too_long:Protocol_error.Bulk_count_too_long in
      match line with
      | None -> Ok (Incomplete t)
      | Some { content; stop } ->
          let* length = bulk_length content in
          scan
            {
              stage = Bulk_body { arguments_remaining; bytes_remaining = length + crlf_length };
              scanned = stop;
              arguments_latest_first = { offset = stop; length } :: t.arguments_latest_first;
            }
            input
    end
  | Bulk_body { arguments_remaining; bytes_remaining } ->
      let available = Unprocessed.length input - t.scanned in
      if available < bytes_remaining then
        Ok
          (Incomplete
             {
               t with
               stage = Bulk_body { arguments_remaining; bytes_remaining = bytes_remaining - available };
               scanned = t.scanned + available;
             })
      else begin
        let stop = t.scanned + bytes_remaining in
        if not (Unprocessed.get input (stop - crlf_length) = '\r' && Unprocessed.get input (stop - 1) = '\n') then
          Error Protocol_error.Missing_crlf_after_bulk
        else if arguments_remaining = 1 then Ok (complete { t with scanned = stop } input)
        else scan { t with stage = Bulk_header { arguments_remaining = arguments_remaining - 1 }; scanned = stop } input
      end
