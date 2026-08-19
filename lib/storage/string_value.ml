type t = { mutable bytes : bytes }
type bit_operation = And | Or | Xor | Not

type error =
  | Negative_offset
  | Offset_out_of_range
  | Invalid_bit of int
  | Invalid_bit_operation
  | Not_an_integer
  | Integer_overflow
  | Not_a_float

let create value = { bytes = Bytes.of_string value }
let empty () = create ""
let to_string value = Bytes.to_string value.bytes
let length value = Bytes.length value.bytes

let range value ~start ~stop =
  match Index_range.normalize ~start ~stop ~length:(length value) with
  | None -> ""
  | Some (first, last) -> Bytes.sub_string value.bytes first (last - first + 1)

let append value suffix =
  value.bytes <- Bytes.cat value.bytes (Bytes.of_string suffix);
  length value

let ensure_length value required =
  if required > length value then (
    let grown = Bytes.make required '\000' in
    Bytes.blit value.bytes 0 grown 0 (length value);
    value.bytes <- grown)

let set_range value ~offset replacement =
  if offset < 0 then Error Negative_offset
  else
    let replacement_length = String.length replacement in
    if replacement_length = 0 then Ok (length value)
    else if offset > Sys.max_string_length - replacement_length then Error Offset_out_of_range
    else (
      ensure_length value (offset + replacement_length);
      Bytes.blit_string replacement 0 value.bytes offset replacement_length;
      Ok (length value))

let bit_shift offset = 7 - (offset mod 8)

let get_bit value ~offset =
  if offset < 0 then Error Negative_offset
  else
    let byte_index = offset / 8 in
    if byte_index >= length value then Ok 0
    else
      let byte = Char.code (Bytes.get value.bytes byte_index) in
      Ok ((byte lsr bit_shift offset) land 1)

let set_bit value ~offset ~bit =
  if offset < 0 then Error Negative_offset
  else if bit <> 0 && bit <> 1 then Error (Invalid_bit bit)
  else
    let byte_index = offset / 8 in
    if byte_index >= Sys.max_string_length then Error Offset_out_of_range
    else (
      ensure_length value (byte_index + 1);
      let current = Char.code (Bytes.get value.bytes byte_index) in
      let shift = bit_shift offset in
      let previous = (current lsr shift) land 1 in
      let updated = if bit = 1 then current lor (1 lsl shift) else current land lnot (1 lsl shift) in
      Bytes.set value.bytes byte_index (Char.chr (updated land 0xff));
      Ok previous)

let popcounts =
  Array.init 256 (fun value ->
      let rec count bits total = if bits = 0 then total else count (bits lsr 1) (total + (bits land 1)) in
      count value 0)

let bit_count ?range value =
  let bounds =
    match range with
    | None -> Index_range.normalize ~start:0 ~stop:(length value - 1) ~length:(length value)
    | Some (start, stop) -> Index_range.normalize ~start ~stop ~length:(length value)
  in
  match bounds with
  | None -> 0
  | Some (first, last) ->
      let total = ref 0 in
      for index = first to last do
        total := !total + popcounts.(Char.code (Bytes.get value.bytes index))
      done;
      !total

let bit_pos value ~bit ?range () =
  if bit <> 0 && bit <> 1 then Error (Invalid_bit bit)
  else
    let value_length = length value in
    match (value_length, range) with
    | 0, None -> Ok (if bit = 0 then 0 else -1)
    | 0, Some _ -> Ok (-1)
    | _ -> (
        let start, stop, has_end =
          match range with
          | None -> (0, value_length - 1, false)
          | Some (start, None) -> (start, value_length - 1, false)
          | Some (start, Some stop) -> (start, stop, true)
        in
        match Index_range.normalize ~start ~stop ~length:value_length with
        | None -> Ok (-1)
        | Some (first, last) -> (
            let rec find_in_byte byte_index shift =
              if shift < 0 then None
              else
                let byte = Char.code (Bytes.get value.bytes byte_index) in
                if (byte lsr shift) land 1 = bit then Some ((byte_index * 8) + (7 - shift))
                else find_in_byte byte_index (shift - 1)
            in
            let rec find byte_index =
              if byte_index > last then None
              else match find_in_byte byte_index 7 with Some position -> Some position | None -> find (byte_index + 1)
            in
            match find first with
            | Some position -> Ok position
            | None when bit = 0 && not has_end -> Ok (value_length * 8)
            | None -> Ok (-1)))

let combine_bits operation sources =
  match (operation, sources) with
  | Not, [ source ] ->
      let result = Bytes.copy source.bytes in
      for index = 0 to Bytes.length result - 1 do
        let byte = Char.code (Bytes.get result index) in
        Bytes.set result index (Char.chr (byte lxor 0xff))
      done;
      Ok { bytes = result }
  | Not, _ | (And | Or | Xor), [] -> Error Invalid_bit_operation
  | (And | Or | Xor), _ ->
      let longest = List.fold_left (fun current source -> max current (length source)) 0 sources in
      let initial = if operation = And then '\255' else '\000' in
      let result = Bytes.make longest initial in
      List.iter
        (fun source ->
          for index = 0 to longest - 1 do
            let source_byte = if index < length source then Char.code (Bytes.get source.bytes index) else 0 in
            let current = Char.code (Bytes.get result index) in
            let combined =
              match operation with
              | And -> current land source_byte
              | Or -> current lor source_byte
              | Xor -> current lxor source_byte
              | Not -> assert false
            in
            Bytes.set result index (Char.chr combined)
          done)
        sources;
      Ok { bytes = result }

let is_decimal text =
  let text_length = String.length text in
  if text_length = 0 then false
  else
    let first = match text.[0] with '-' | '+' -> 1 | _ -> 0 in
    if first = text_length then false
    else
      let rec digits index =
        index = text_length
        ||
        let char = text.[index] in
        char >= '0' && char <= '9' && digits (index + 1)
      in
      digits first

let incr_by value increment =
  let current = to_string value in
  match if is_decimal current then Int64.of_string_opt current else None with
  | None -> Error Not_an_integer
  | Some number ->
      let overflows =
        (increment > 0L && number > Int64.sub Int64.max_int increment)
        || (increment < 0L && number < Int64.sub Int64.min_int increment)
      in
      if overflows then Error Integer_overflow
      else
        let result = Int64.add number increment in
        value.bytes <- Bytes.of_string (Int64.to_string result);
        Ok result

let is_float_syntax text =
  let text_length = String.length text in
  let is_digit char = char >= '0' && char <= '9' in
  let consume_digits index =
    let rec loop current = if current < text_length && is_digit text.[current] then loop (current + 1) else current in
    loop index
  in
  if text_length = 0 then false
  else
    let first = match text.[0] with '-' | '+' -> 1 | _ -> 0 in
    let integer_end = consume_digits first in
    let fraction_start = if integer_end < text_length && text.[integer_end] = '.' then integer_end + 1 else integer_end in
    let fraction_end = consume_digits fraction_start in
    let has_digits = integer_end > first || fraction_end > fraction_start in
    if not has_digits then false
    else if fraction_end < text_length && (text.[fraction_end] = 'e' || text.[fraction_end] = 'E') then
      let exponent_start =
        if fraction_end + 1 < text_length && (text.[fraction_end + 1] = '-' || text.[fraction_end + 1] = '+') then
          fraction_end + 2
        else fraction_end + 1
      in
      exponent_start < text_length && consume_digits exponent_start = text_length
    else fraction_end = text_length

let same_float left right = Int64.bits_of_float left = Int64.bits_of_float right

let format_float value =
  if value = 0. then "0"
  else
    let rec shortest precision =
      let candidate = Printf.sprintf "%.*g" precision value in
      match float_of_string_opt candidate with
      | Some parsed when same_float parsed value -> candidate
      | _ -> shortest (precision + 1)
    in
    shortest 1

let incr_by_float value increment =
  let current = to_string value in
  match if is_float_syntax current then float_of_string_opt current else None with
  | None -> Error Not_a_float
  | Some number ->
      let result = number +. increment in
      if (not (Float.is_finite number && Float.is_finite increment)) || not (Float.is_finite result) then Error Not_a_float
      else (
        value.bytes <- Bytes.of_string (format_float result);
        Ok result)
