type t = Forever | After of { nanoseconds : int }

let is_digit = function '0' .. '9' -> true | _ -> false
let is_sign = function '+' | '-' -> true | _ -> false

let is_decimal_number text =
  let length = String.length text in
  let holds at accepts = at < length && accepts text.[at] in
  let rec past_digits at = if holds at is_digit then past_digits (at + 1) else at in
  let past_sign at = if holds at is_sign then at + 1 else at in
  let integer_start = past_sign 0 in
  let integer_stop = past_digits integer_start in
  let fraction_start = if holds integer_stop (Char.equal '.') then integer_stop + 1 else integer_stop in
  let fraction_stop = past_digits fraction_start in
  let mantissa_digits = integer_stop - integer_start + (fraction_stop - fraction_start) in
  let exponent_stop =
    if holds fraction_stop (fun byte -> byte = 'e' || byte = 'E') then
      let digits_start = past_sign (fraction_stop + 1) in
      let digits_stop = past_digits digits_start in
      if digits_stop > digits_start then Some digits_stop else None
    else Some fraction_stop
  in
  mantissa_digits > 0 && exponent_stop = Some length

let seconds_no_duration_holds = 0x1p64
let nanoseconds_no_clock_reaches = 0x1p61

let parse text =
  match if is_decimal_number text then float_of_string_opt text else None with
  | None -> Error Error.Timeout_not_a_float
  | Some seconds when not (Float.is_finite seconds) -> Error Error.Timeout_not_a_float
  | Some seconds when seconds < 0.0 -> Error Error.Negative_timeout
  | Some seconds when seconds = 0.0 -> Ok Forever
  | Some seconds when seconds >= seconds_no_duration_holds -> Error Error.Timeout_not_a_float
  | Some seconds ->
      let nanoseconds = Float.round (seconds *. 1e9) in
      if nanoseconds >= nanoseconds_no_clock_reaches then Ok Forever else Ok (After { nanoseconds = Float.to_int nanoseconds })
